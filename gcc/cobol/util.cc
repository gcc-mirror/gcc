/*
 * Copyright (c) 2021-2026 Symas Corporation
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions are
 * met:
 *
 * * Redistributions of source code must retain the above copyright
 *   notice, this list of conditions and the following disclaimer.
 * * Redistributions in binary form must reproduce the above
 *   copyright notice, this list of conditions and the following disclaimer
 *   in the documentation and/or other materials provided with the
 *   distribution.
 * * Neither the name of the Symas Corporation nor the names of its
 *   contributors may be used to endorse or promote products derived from
 *   this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
 * "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
 * LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
 * A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
 * OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
 * SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
 * LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
 * DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
 * THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
 * (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
 * OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

#include "cobol-system.h"
#include <coretypes.h>
#include <tree.h>
#include <fold-const.h>
#undef yy_flex_debug

#include <langinfo.h>

#include <coretypes.h>
#include <version.h>
#include <demangle.h>
#include <intl.h>
#include <backtrace.h>
#include <diagnostic.h>
#include <opts.h>

#include "util.h"
#include "cbldiag.h"
#include "cdfval.h"
#include "lexio.h"

#include "tm.h"
#include "../../libgcobol/ec.h"
#include "../../libgcobol/common-defs.h"
#include "symbols.h"
#include "inspect.h"
#include "../../libgcobol/io.h"
#include "genapi.h"
#include "genutil.h"
#include "../../libgcobol/cobol-endian.h"
#include "../../libgcobol/charmaps.h"
#include "../../libgcobol/valconv.h"

#include "tm.h"
#include "target.h"

#pragma GCC diagnostic ignored "-Wunused-result"
#pragma GCC diagnostic ignored "-Wmissing-field-initializers"

// External declarations.
extern FILE * yyin;
extern int yyparse(void);

extern int demonstration_administrator(int N);

#if !defined (HAVE_GET_CURRENT_DIR_NAME)
/* Posix platforms might not have get_current_dir_name but should have
   getcwd() and PATH_MAX.  */
#if __has_include (<limits.h>)
# include <limits.h>
#endif
/* The Hurd doesn't define PATH_MAX.  */
#if !defined (PATH_MAX) && defined(__GNU__)
# define PATH_MAX 4096
#endif
static inline char *
get_current_dir_name ()
{
  /* Use libiberty's allocator here.  */
  char *buf = static_cast<char *>(xmalloc (PATH_MAX));
  return getcwd (buf, PATH_MAX);
}
#endif

/*
 * For printing messages, usually the size of the thing is some kind of string
 * length, and doesn't really need a size_t.  For message formatting, use a
 * simple unsigned long, and warn if that's no good.  "gb4" here stands for
 * "4 Gigabytes".
 */
unsigned long
gb4( size_t input ) {
  if( input != static_cast<unsigned long>(input) ) {
    dbgmsg("size too large to print: %lx:%lx",
	   (unsigned long)(input >> (4 * sizeof(unsigned long))),
	   static_cast<unsigned long>(input));
  }
  return input;
}

/*
 * Most CDF Directives -- those that have state -- can be pushed and popped.
 * This class maintains stacks of them, with each stack having a "default
 * value" that may be updated, without push/pop, via a CDF directive or
 * command-line option.  A push to a stack pushes the default value onto it; a
 * pop copies the top of the stack to the default value.
 *
 * Supported:
 *   CALL-CONVENTION
 *   COBOL-WORDS
 *   DEFINE
 *   DISPLAY
 *   IF
 *   POP
 *   PUSH
 *   SOURCE FORMAT
 *   TURN
 * not supported
 *   EVALUATE
 *   FLAG-02
 *   FLAG-14
 *   LEAP-SECOND
 *   LISTING
 *   PAGE
 *   PROPAGATE
 *   REF-MOD-ZERO-LENGTH
 *
 * >>PUSH ALL calls the class's push() method.
 * >>POP ALL calls the class's pop() method.
 */
class cdf_directives_t
{
  template <typename T>
  class cdf_stack_t : private std::stack<T> { // cppcheck-suppress noConstructor
    T current_value;
    const T& top() const { return std::stack<T>::top(); }
    bool empty() const { return std::stack<T>::empty(); }
   public:
    void value( const T& value ) {
      current_value = value;
      dbgmsg("cdf_directives_t::%s: %s", __func__, str(current_value).c_str());
    }
    T& value() {
      return current_value;
    }
    void push() {
      std::stack<T>::push(value());
      dbgmsg("cdf_directives_t::%s: %s", __func__, str(top()).c_str());
    }
    void pop() {
      if( empty() ) {
        error_msg(cbl_loc_t(), "CDF stack empty"); // cppcheck-suppress syntaxError
        return;
      }
      current_value = top();
      std::stack<T>::pop();
      dbgmsg("cdf_directives_t::%s: %s", __func__, str(current_value).c_str());
    }
  protected:
    static std::string str(cbl_call_convention_t arg) {
      char output[2] = { static_cast<char>(arg) };
      return std::string("call-convention ") + output;
    }
    static std::string str(current_tokens_t) {
      return "<cobol-words>";
    }
    static std::string str(cdf_values_t) {
      return "<dictionary>";
    }
    static std::string str(cbl_enabled_exceptions_t) {
      return "<enabled_exceptions>";
    }
  };

 public:
  cdf_stack_t<cbl_call_convention_t> call_convention;
  cdf_stack_t<current_tokens_t> cobol_words;
  cdf_stack_t<cdf_values_t> dictionary;   // DEFINE
  cdf_stack_t<cbl_enabled_exceptions_t> enabled_exceptions;

  cdf_directives_t() {
    call_convention.value() = cbl_call_cobol_e;
  }

  void push() {
    call_convention.push();
    cobol_words.push();
    dictionary.push();
    enabled_exceptions.push();
  }
  void pop() {
    call_convention.pop();
    cobol_words.pop();
    dictionary.pop();
    enabled_exceptions.pop();
  }
};
static cdf_directives_t cdf_directives;

void
current_call_convention( cbl_call_convention_t convention) {
  cdf_directives.call_convention.value(convention);
}
cbl_call_convention_t
current_call_convention() {
  return cdf_directives.call_convention.value();
}

current_tokens_t&
cdf_current_tokens() {
  return cdf_directives.cobol_words.value();
}

cdf_values_t&
cdf_dictionary() {
  return cdf_directives.dictionary.value();
}

// elements permitted in a program or function prototype
static const std::set<dspc_t> prototype_elements {
  dspc_identification_div_e,
  dspc_options_para_e,
  ////_arithmetic_clause_e, disallowed
  dspc_default_rounded_clause_e,
  dspc_entry_convention_clause_e,
  dspc_float_binary_clause_e,
  dspc_float_decimal_clause_e,
  dspc_initialize_clause_e,
  dspc_intermediate_rounding_clause_e,

  dspc_environment_div_e,
  dspc_configuration_section_e,
  dspc_source_computer_paragraph_e,
  ////_object_computer_paragraph_e, disallowed

  // permitted special names clauses
  dspc_special_names_paragraph_e,
  dspc_alphabet_name_clause_e,
  dspc_currency_sign_clause_e,
  dspc_decimal_point_is_comma_clause_e,
  dspc_locale_clause_e,
  dspc_symbolic_characters_clause_e,

  // no i-o section, and we assume no repository paragraph

  dspc_data_div_e,
  dspc_linkage_section_e,

  dspc_procedure_div_e, // only header is allowed
  dspc_procedure_header_e,
};

bool
cbl_prototype_ok( const cbl_loc_t& loc, size_t iprog, dspc_t clause ) {
  bool prototyping = cbl_label_of(symbol_at(iprog))->prototype;
  if( prototyping && 0 == prototype_elements.count(clause) ) {
    error_msg( loc, "syntax not allowed for PROTOTYPE" );
    return false;
  }
  return true;
}

cbl_enabled_exceptions_t&
cdf_enabled_exceptions() {
  return cdf_directives.enabled_exceptions.value();
}

void cdf_push() { cdf_directives.push(); }
void cdf_push_call_convention() { cdf_directives.call_convention.push(); }
void cdf_push_current_tokens() { cdf_directives.cobol_words.push(); }
void cdf_push_dictionary() { cdf_directives.dictionary.push(); }
void cdf_push_enabled_exceptions() { cdf_directives.enabled_exceptions.push(); }

void cdf_pop() { cdf_directives.pop(); }
void cdf_pop_call_convention() { cdf_directives.call_convention.pop(); }
void cdf_pop_current_tokens() { cdf_directives.cobol_words.pop(); }
void cdf_pop_dictionary() { cdf_directives.dictionary.pop(); }
void cdf_pop_enabled_exceptions() { cdf_directives.enabled_exceptions.pop(); }

void cdf_unreachable() { gcc_unreachable(); }

/*
 * Construct a cbl_field_t from a CDF literal, to be installed in the symbol table.
 */
static cbl_field_t
cdf_literalize( const cbl_loc_t& loc,
                const std::string& name, const cdfval_t& value,
                bool set_initial = true ) {
    cbl_field_t field;

    if( value.is_numeric() ) {
      auto initial = xasprintf("%ld", (long)value.as_number());
      auto len = strlen(initial);
      cbl_field_data_t data(len, len, len,0, initial); // digits == len, no rdigits
      data.valify();
      field = cbl_field_t{ FldLiteralN, constant_e, data, 0, name.c_str()};
      field.codeset.set();
    } else {
      auto len = strlen(value.string);
      cbl_field_data_t data(len, len);
      data.original(xstrdup(value.string));
      field = cbl_field_t{ FldLiteralA, constant_e, data, 0, name.c_str() };
      field.set_attr(quoted_e);
      field.codeset.set();
      if( set_initial ) {
        field.set_initial(loc);
      }
    }

    return field;
}

cbl_file_t *
cdf_file( size_t program, const cbl_name_t name ) {
  symbol_elem_t *e = symbol_file(program, name);
  if( e && e->type == SymFile ) {
    return cbl_file_of(e);
  }
  return nullptr;
}

size_t
cdf_file_index( const cbl_file_t *file ) {
  return symbol_index(symbol_elem_of(file));
}

const char *
cdf_file_name( const cbl_file_t *file ) {
  return file->name;
}

void
cdf_field_add( const cbl_loc_t& loc, const std::string& name, const cdfval_t& value ) {
  if( symbols_begin() < symbols_end() ) {
    cbl_field_t field = cdf_literalize(loc, name, value);
    auto e = symbol_field_add(current_program_index(), &field);
    update_prior_invalid_field( cbl_field_of(e) );
  }
}

const std::list<cbl_field_t>
cdf_literalize() {
  std::list<cbl_field_t> fields;
  auto dict = cdf_dictionary();

  for( auto elem : dict ) {
    std::string name(elem.first);
    const cdfval_t& value(elem.second);

    fields.push_back(cdf_literalize(cbl_loc_t(), name, value, false));
  }
  return fields;
}

const char *
symbol_type_str( enum symbol_type_t type )
{
    switch(type) {
    case SymFilename:
        return "SymFilename";
    case SymField:
        return "SymField";
    case SymLabel:
        return "SymLabel";
    case SymSpecial:
        return "SymSpecial";
    case SymLocale:
        return "SymLocale";
    case SymAlphabet:
        return "SymAlphabet";
    case SymFile:
        return "SymFile";
    case SymDataSection:
        return "SymDataSection";
    }
    cbl_internal_error("%s:%d: invalid %<symbol_type_t%> %d", __func__, __LINE__, type);
    return "???";
}

const char *
cbl_field_type_str( enum cbl_field_type_t type )
{
  switch(type) {
  case FldDisplay:
    return "FldDisplay";
  case FldInvalid:
    return "Fld"; // Invalid";
  case FldGroup:
    return "FldGroup";
  case FldAlphanumeric:
    return "FldAlphanumeric";
  case FldNumericBinary:
    return "FldNumericBinary";
  case FldFloat:
    return "FldFloat";
  case FldNumericBin5:
    return "FldNumericBin5";
  case FldPacked:
    return "FldPacked";
  case FldNumericDisplay:
    return "FldNumericDisplay";
  case FldNumericEdited:
    return "FldNumericEdited";
  case FldAlphaEdited:
    return "FldAlphaEdited";
  case FldLiteralA:
    return "FldLiteralA";
  case FldLiteralN:
    return "FldLiteralN";
  case FldClass:
    return "FldClass";
  case FldConditional:
    return "FldConditional";
  case FldForward:
    return "FldForward";
  case FldIndex:
    return "FldIndex";
  case FldSwitch:
    return "FldSwitch";
  case FldPointer:
    return "FldPointer";
 }
  ////cbl_internal_error("%s:%d: invalid %<field_type_t%> %d", __func__, __LINE__, type);
  return "???";
}

const char *
cbl_field_type_name( enum cbl_field_type_t type )
{
  switch(type) {
  case FldDisplay:
    return "DISPLAY";
  case FldInvalid:
    return ""; // Invalid";
  case FldGroup:
    return "GROUP";
  case FldAlphanumeric:
    return "ALPHANUMERIC";
  case FldNumericBinary:
    return "NUMERIC-BINARY";
  case FldFloat:
    return "FLOAT";
  case FldNumericBin5:
    return "COMPUTATIONAL-5";
  case FldPacked:
    return "PACKED-DECIMAL";
  case FldNumericDisplay:
    return "NUMERIC-DISPLAY";
  case FldNumericEdited:
    return "NUMERIC-EDITED";
  case FldAlphaEdited:
    return "ALPHANUMERIC-EDITED";
  case FldLiteralA:
    return "ALPHANUMERIC LITERAL";
  case FldLiteralN:
    return "NUMERIC LITERAL";
  case FldClass:
    return "CLASS";
  case FldConditional:
    return "CONDITIONAL";
  case FldForward:
    return "FORWARD";
  case FldIndex:
    return "INDEX";
  case FldSwitch:
    return "SWITCH";
  case FldPointer:
    return "POINTER";
 }
  cbl_internal_error("%s:%d: invalid %<symbol_type_t%> %d", __func__, __LINE__, type);
  return "???";
}

const char *
cbl_logop_str( enum logop_t op )
{
  switch(op) {
  case not_op:
    return "not_op";
  case and_op:
    return "and_op";
  case or_op:
    return "or_op";
  case xor_op:
    return "xor_op";
  case xnor_op:
    return "xnor_op";
  case true_op:
    return "true_op";
  case false_op:
    return "false_op";
  }
  dbgmsg("%s:%d: invalid logop_t %d", __func__, __LINE__, op);
  return "???";
}

cbl_field_t
determine_intermediate_type( const cbl_refer_t& aref,
                             int op __attribute__ ((unused)),
                             const cbl_refer_t& bref )
  {
  cbl_field_t output = {};

  if( aref.field->type == FldFloat || bref.field->type == FldFloat )
    {
    output.type = FldFloat;
    output.data.capacity(16);
    output.attr = (intermediate_e );
    }
  else if(   op == '*'
          && aref.field->data.digits + bref.field->data.digits
                                                      > MAX_FIXED_POINT_DIGITS)
    {
    output.type = FldFloat;
    output.data.capacity(16);
    output.attr = (intermediate_e );
    }
  else
    {
    output.type = FldNumericBin5;
    output.data.capacity(16);
    output.attr = (intermediate_e | signable_e );
    }

  return output;
  }

static char regexmsg[80];

static int
named_constant( const cbl_name_t name, cbl_field_type_t *type_out ) {
  int output = -1;

  auto e = symbol_field( current_program_index(), 0, name );
  if( e && e->type == SymField ) {
    auto f = cbl_field_of(e);
    if( is_numeric(f->type) ) {
      if( f->has_attr(constant_e) && is_numeric(f->type) ) {
        auto result = f->data.int64_of();
        if( result.second) output = result.first;
      }
    } else {
      *type_out = f->type;
    }
  }
  return output;
}

/*
 * Scan part of the picture, parsing any repetition count.  Return the parsed
 * count (a named constant, perhaps), and an index to any remaining input.  Use
 * negative position to indicate failure.
 */
extern cbl_loc_t yylloc;

std::pair<uint32_t, int>
repeat_count(const cbl_loc_t& loc, const char picture[])
{
  char ch;
  long count = 0;
  int pos = -1;

  int n = sscanf(picture, "%c(%ld)%n", &ch, &count, &pos);

  if( n == 2 ) {
    if( count == 0 ) {
      error_msg(loc, "%<(0)%> invalid in PICTURE (ISO 2023 13.18.40.3)");
    } else if( count < 0 ) {
      error_msg(loc, "not a positive integer constant: %ld", count);
    } else {
      uint32_t n = count;
      if( n != count ) {
        error_msg(loc, "count exceeds 4 GB: %ld", count);
      }
    }
  } else {
    cbl_name_t name;
    cbl_field_type_t type = FldInvalid;
    n = sscanf(picture, "%c(%s)%n", &ch, name, &pos);

    if( n == 2 ) {
      auto ename = name + sizeof(name);
      auto p = std::find(name, ename, ')');
      if( p < ename ) *p = '\0';
      if( (count = named_constant(name, &type)) <= 0 ) {
        if( is_numeric(type) ) {
          if( count == 0 ) {
            error_msg(loc, "%qs is 0, invalid in PICTURE (ISO 2023 13.18.40.3)", name);
          } else {
            error_msg(loc, "not a positive integer constant: %qs: %ld", name, count);
          }
        } else {
          error_msg(loc, "not an integer constant: %qs", name);
        }
      } else {
        uint32_t n = count;
        if( n != count ) {
          error_msg(loc, "count exceeds 4 GB: %qs: %ld", name, count);
        }
      }
    }
  }

  if( n == 2 && 0 <= count ) {
    return {count, pos};
  }

  return {0, -1};
}

std::pair<uint32_t, int>
repeat_count(const char picture[])
{
  return repeat_count(yylloc, picture);
}

const char *numed_message;

extern int yydebug, yy_flex_debug;

bool
cbl_field_data_t::is_alpha_edited() const {
  static const char valid[] = "abxABX90/(),.";
  assert(picture);
  auto ep = picture + strlen(picture);

  // Find first character that is not part of an alpha-edited PICTURE.
  auto p = std::find_if( picture, ep,
                         []( char ch ) {
                           if( strchr(valid, ch) ) return false;
                           if( ISDIGIT(ch) ) return false;
                           if( symbol_decimal_point() == ch ) return false;
                           if( symbol_currency(ch) ) return false;
                           return true;
                         } );
  if( p != ep ) {
    dbgmsg( "%s: bad character '%c' at %.*s<-- in '%s'",
            __func__, *p, int(p - picture) + 1, picture, picture );
    return false;
  }
  return true;
}

bool
is_numeric_edited( const char picture[] ) {
  static const char valid[] = "BbPpVvZz90/(),.+-*"; // and CR DB
  const char *p;
  assert(picture);

  if( strstr(picture, "(0)") ) {
    numed_message = "'(0)' invalid in PICTURE (ISO 2023 13.18.40.3)";
    return false;
  }

  // check for correct parenthetical constructs
  for( p=picture; (p = strchr(p, '(')) != NULL; p++ ) {
    int v, n, pos;
    n = sscanf(++p, "%d%n", &v, &pos);
    numed_message = NULL;

    if( n == -1  ) {
      numed_message = "invalid repeat-count in PICTURE";
    } else if( n == 0  ) {
      numed_message = "invalid repeat-count in PICTURE";
    } else if( p[pos] != ')' ) {
      numed_message = "unbalanced parentheses in PICTURE";
    }
    if( numed_message ) return false;
  }
  // check for dangling right parenthesis
  for( p=picture; (p = strchr(p, ')')) != NULL; p++ ) {
    auto prior = p;
    while( picture < prior-- ) {
      if( ISDIGIT(*prior) ) continue;
      if( *prior  == '(' ) break;
      numed_message = "unbalanced parentheses in PICTURE";
      return false;
    }
  }

  if( (strchr(picture, 'Z') || strchr(picture, 'z')) && strchr(picture, '*') ) {
    numed_message = "Z and * are mutually exclusive";
    return false;
  }

  for( p = picture; *p != '\0'; p++ ) {
    if( strchr(valid, *p) ) continue;
    if( ISDIGIT(*p) ) continue;
    if( symbol_decimal_point() == *p ) continue;
    if( symbol_currency(*p) ) continue;

    switch(*p) { // test for CR or DB
    case 'C': case 'c':
      if( TOUPPER(*++p) == 'R' ) continue;
      numed_message = "expected CR in PICTURE";
      break;
    case 'D': case 'd':
      if( TOUPPER(*++p) == 'B' ) continue;
      numed_message = "expected DB in PICTURE";
      break;
    default:
      numed_message = xasprintf("invalid PICTURE character "
                                "'%c' at offset " HOST_SIZE_T_PRINT_UNSIGNED
                                " in '%s'",
                                *p, (fmt_size_t)(p - picture), picture);
      break;
    }

    dbgmsg( "%s: no, because '%c' at %.*s<-- in '%s'",
            __func__, *p, int(p - picture) + 1, picture, picture );

    return false;
  }
  return true;
}

char *
normalize_picture( char picture[] )
{
    int erc;
    char *p;

    regex_t *preg = NULL;
    const char regex[] = "([AX9])[(]([[:digit:]]+)[)]";
    int cflags = REG_EXTENDED | REG_ICASE;
    regmatch_t pmatch[4];

    if( (erc = regcomp(preg, regex, cflags)) != 0 ) {
      regerror(erc, preg, regexmsg, sizeof(regexmsg));
      dbgmsg( "%s:%d: could not compile regex: %s", __func__, __LINE__, regexmsg );
      return picture;
    }

    while( (erc = regexec(preg, picture, COUNT_OF(pmatch), pmatch, 0)) == 0 ) {
      assert(pmatch[1].rm_so != -1 && pmatch[1].rm_so < pmatch[1].rm_eo);
      size_t len = pmatch[1].rm_eo - pmatch[1].rm_so;
      assert(len == 1);
      const char *start = picture + pmatch[1].rm_so;

      assert(pmatch[2].rm_so != -2 && pmatch[2].rm_so < pmatch[2].rm_eo);
      len = pmatch[2].rm_eo - pmatch[2].rm_so;
      assert(len > 0);

      /*
       * Overwrite e.g. A(4) with AAAA.
       */
      assert(pmatch[2].rm_so == pmatch[1].rm_eo + 1); // character paren number
      p = picture + pmatch[2].rm_so;
      len = 0;
      fmt_size_t lenf = 0;
      if( 1 != sscanf(p, "%" GCC_PRISZ "u", &lenf) ) {
        dbgmsg("%s:%d: no number found in '%s'", __func__, __LINE__, p);
        goto irregular;
      }
      len = lenf;
      if( len == 0 ) {
        dbgmsg("%s:%d: ZERO length found in '%s'", __func__, __LINE__, p);
        goto irregular;
      }

      std::vector <char> pic(len + 1, '\0');
      memset(pic.data(), *start, len);
      const char *finish = picture + pmatch[2].rm_eo,
        *eopicture = picture + strlen(picture);

      p = xasprintf( "%*s%s%*s",
                     (int)(start - picture), picture,
                     pic.data(),
                     (int)(eopicture - finish), finish );

      free(picture);
      picture = p;
    }
    assert(erc == REG_NOMATCH);

irregular:
    regfree(preg);

    return picture;
}

static bool
memall( const char picture[], char ch )
{
    for( const char *p=picture; *p != '\0'; p++ ) {
        if( *p != ch ) {
            return false;
        }
    }
    return true;
}

static const char *
match( const char picture[], const char pattern[] )
{
    int erc;

    regex_t *preg = NULL;
    int cflags = REG_EXTENDED;
    regmatch_t pmatch[1];

    if( (erc = regcomp(preg, pattern, cflags)) != 0 ) {
        regerror(erc, preg, regexmsg, sizeof(regexmsg));
        dbgmsg( "%s:%d: could not compile regex: %s", __func__, __LINE__, regexmsg );
        return picture;
    }

    if( (erc = regexec(preg, picture, COUNT_OF(pmatch), pmatch, 0)) != 0 ) {
        assert(erc == REG_NOMATCH);
        return NULL;
    }
    assert(pmatch[0].rm_so != -1);
    return picture + pmatch[0].rm_so;
}

bool
is_elementary( enum cbl_field_type_t type )
{
    switch(type) {
    case FldDisplay:
    case FldInvalid:
    case FldGroup:
    case FldLiteralA:
    case FldLiteralN:
    case FldClass:
    case FldConditional:
    case FldForward:
    case FldIndex:
    case FldSwitch:
      return false;
    case FldPointer:
    case FldAlphanumeric:
    case FldPacked:
    case FldNumericDisplay:
    case FldNumericEdited:
    case FldAlphaEdited:
    case FldNumericBinary:
    case FldNumericBin5:
    case FldFloat:
      return true; // takes up space
    }
    cbl_internal_error("%s:%d: invalid %<symbol_type_t%> %d", __func__, __LINE__, type);
    return false;
}

static bool
is_numericish( cbl_field_type_t type ) {
  return
    type == FldNumericDisplay ||
    type == FldNumericEdited  || is_numeric(type);
}

static inline bool
is_numericish( const struct cbl_field_t *field ) {
  return is_numericish(field->type);
}

static bool
integer_move_ok( const cbl_field_t *src, const cbl_field_t *tgt ) {
  if( is_numericish(src) &&
      ! (tgt->type == FldInvalid || is_literal(tgt)) ) {
    if( src->data.rdigits > 0 ) {
      dbgmsg("%s has %d rdigits", src->name, src->data.rdigits);
    }
    return src->data.rdigits == 0;
  }
  return integer_move_ok( tgt, src );
}

static bool
is_alphanumeric( const cbl_field_t *field ) {
  assert(field);

  if( is_elementary(field->type) ) {
    switch(field->type) {
    case FldAlphanumeric:
    case FldPacked:
    case FldNumericDisplay:
    case FldNumericEdited:
    case FldAlphaEdited:
    case FldNumericBinary:
      return true;
    case FldNumericBin5:
    case FldFloat:
      return false;
    default:
      break;
    }
    return false;
  }

  if( field->type != FldGroup ) return false;

  const struct symbol_elem_t *e = symbol_elem_of(field);

  for( ++e; e < symbols_end(); e++ ) {
    if( e->type != SymField ) {
      // Ignore non-fields:
      continue;
    }
    const uint32_t level = cbl_field_of(e)->level;
    if( level == 88 ) continue;
    if( level <= field->level || level == LEVEL77 ) {
      break; // stop if next field is higher in the hierarchy
    }

    if( ! is_alphanumeric(cbl_field_of(e)) ) {
      return false;
    }
  }
  return true;
}

/*
 * When setting a field's type, there is a 3-way test involving:
 *   1.  The current value of cbl_field_t::type
 *   2.  The value of cbl_field_t::usage, from USAGE or parent's USAGE
 *   3.  The candidate (proposed new type)
 *
 * cbl_field_t::usage == FldInvalid indicates no prescribed
 * type. Type-setting succeeds unless the candidate cannot override
 * the current type.
 *
 * A candidate of FldDisplay updates cbl_field_t::usage only, and only
 * if it is FldInvalid, provided the cbl_field_t::type is either
 * FldInvalid or displayable.  FldDisplay isn't really a type, but a
 * kind of type: it constrains what the type may be set to.
 *
 * When cbl_field_t::usage == FldDisplay, the candidate type must be
 * displayable, else the update is rejected.
 *
 * If the candidate passes the usage test, we consider the current type.
 *
 * cbl_field_t::type == FldInvalid indicates no defined type
 * (yet). The candidate type becomes the type.  Otherwise, the
 * candidate must match the type, or can override it.
 */
static bool
is_displayable( cbl_field_type_t type ) {
  switch(type) {
  case FldDisplay:
  case FldAlphaEdited:
  case FldAlphanumeric:
  case FldNumericDisplay:
  case FldNumericEdited:
    return true;
  default: break;
  }
  return false;
}

// disallow implausible combinations
static bool
plausible_usage( cbl_field_type_t usage, cbl_field_type_t candidate ) {
  switch(usage) {
  case FldInvalid:
    return true;
  case FldDisplay:
    return is_displayable(candidate);
  case FldGroup:
    gcc_unreachable();
  default:
    if( candidate == FldDisplay ) return false; // because overrides FldInvalid only
    break;
  }

  assert(is_elementary(usage));
  assert(is_elementary(candidate));
  return usage == candidate || (is_numericish(usage) && is_numericish(candidate));
}

cbl_field_t *
symbol_field_index_set( cbl_field_t *field ) {
  static const cbl_field_data_t data { 0, 8 };

  field->data = data;

  field->type = FldIndex;
  field->attr &= ~size_t(signable_e);

  return field;
}

bool
symbol_field_type_update( cbl_field_t *field,
                          cbl_field_type_t candidate, bool is_usage ) {

  if( is_usage && (candidate == FldIndex || candidate == FldPointer)  ) {
    field->usage = candidate;
    switch(field->type) {
    case FldInvalid:
    case FldIndex:
    case FldPointer:
      // set the type
      field->type = candidate;
      if( field->data.capacity() == 0 ) {
        static const cbl_field_data_t data = {0, 8, 0, 0, NULL};
        field->data = data;
        field->attr &= ~size_t(signable_e);
      }
      return true;
    default:
      break;
    }
    return false;  // type unchanged
  }

  assert(candidate == FldDisplay || is_elementary(candidate));
  assert(field->type != FldDisplay); // can never be
  assert(field->usage == FldInvalid ||
         field->usage == FldDisplay || is_elementary(field->usage));

  if( ! (field->type == FldInvalid ||
         field->type == FldGroup   || is_elementary(field->type)) ) {
    return false; // semantic user error
  }

  // type matches itself
  if( field->type == candidate ) {
    if( is_usage ) field->usage = candidate;
    field->codeset.set();
    return true;
  }
  if( is_usage && field->usage == candidate ) return true;

  if( ! plausible_usage(field->usage, candidate) ) return false;

  /*
   *  FldDisplay candidate
   */
  if( candidate == FldDisplay ) {  // update usage at most
    if( field->type == FldInvalid ||
        field->type == FldGroup ||
        is_displayable(field->type) ) {
      field->usage = candidate;
      return true;
    }
    return false;
  }

  assert(field->type != candidate && is_elementary(candidate));

  /*
   *  Concrete usage candidate.  Update usage first (if USAGE clause), then type.
   */
  if( is_usage ) {
    switch(field->type) {
    case FldDisplay:
      gcc_unreachable(); // type is never just "display"
      break;
    case FldAlphaEdited:
      break;
    case FldNumericEdited:
    case FldPointer:
      if( is_numeric(candidate) ) {
        return false;
      }
      __attribute__((fallthrough));
    case FldInvalid:
    case FldGroup:
    case FldNumericDisplay:
      field->usage = candidate;
      break;
    case FldLiteralA:
    case FldLiteralN:
    case FldClass:
    case FldConditional:
    case FldForward:
    case FldIndex:
    case FldSwitch:
      gcc_unreachable();
    case FldAlphanumeric:
      // MF and GNU allow pic x usage comp-5.
      // Dialect enforcement in that case is in field_binary_usage.
      if( candidate != FldNumericBin5 ) return false;
      __attribute__((fallthrough));
    case FldFloat:
    case FldNumericBin5:
    case FldNumericBinary:
    case FldPacked:
      assert(field->type != candidate); // ensured by test at start of function
      field->usage = candidate;
    }
  }

  // Now, apply (possibly new) usage to type
  assert( !is_usage || field->usage == candidate );

  /*
   *  Concrete type candidate
   */
  switch(field->usage) {
  case FldInvalid: // no USAGE clause yet, and not now either
    // maybe update encoding
    switch( field->type ) {
    case FldAlphaEdited:
    case FldNumericEdited:
      field->type = candidate;
      field->attr |= numeric_group_attrs(field);
      return field->codeset.set();
    case FldNumericDisplay:
      // If the field is already defined as Numeric Display, it cannot be
      // converted to Numeric Edited if it is signed.
      if( candidate == FldNumericEdited) {
        if( field->has_attr(signable_e) ) return false;
      }
      break;
    default:
      // If the field is already defined as a binary numeric type (not
      // Display), it cannot be converted to NumericEdited.
      if( candidate == FldNumericEdited) {
        if( is_numeric(field->type) ) return false;
      }
      break;
    }
    field->type = candidate;
    field->attr |= numeric_group_attrs(field);
    return true;
  case FldDisplay:
    if( is_displayable(candidate) ) {
      field->type = candidate;
      field->attr |= numeric_group_attrs(field);
      if( field->codeset.valid() ) return true;
      return field->codeset.set();
    }
    break;
  case FldAlphaEdited:
  case FldAlphanumeric:
    assert( dialect_mf() && field->has_attr(all_x_e) );
    // convert all X's alphanumeric to numeric
    field->clear_attr(all_x_e);
    field->type = field->usage;
    field->attr |= numeric_group_attrs(field);
    if( ! field->codeset.valid() ) return field->codeset.set();
    return true;
  case FldNumericDisplay:
  case FldNumericEdited:
  case FldGroup:
  case FldLiteralA:
  case FldLiteralN:
  case FldClass:
  case FldConditional:
  case FldForward:
  case FldSwitch:
  case FldPointer:
    // invalid usage value
    gcc_unreachable();
    break;
  case FldIndex:
    if( field->usage == candidate ) {
      field->type = candidate;
      return true;
    }
    break;
  case FldFloat:
  case FldNumericBin5:
  case FldNumericBinary:
  case FldPacked:
    if( field->usage == candidate ) {
      field->type = candidate;
      return true;
    }
    if( candidate == FldNumericDisplay ) {
      field->type = field->usage;
      field->attr |= numeric_group_attrs(field);
      return true;
    }
    break;
  }
  return false;
}

bool
redefine_field( cbl_field_t *field ) {
  const cbl_field_t *primary = symbol_redefines(field);
  bool fOK = true;

  if( !primary ) return false;

  if( field->type == FldInvalid ) { // no PICTURE
    field->type = primary->type;
    field->data = primary->data;
    field->data.initial = NULL;
  }

  if( field->data.capacity() == 0 ) field->data = primary->data;

  if( is_numeric(field->type) && field->usage == FldDisplay ) {
    fOK = symbol_field_type_update(field, FldNumericDisplay, false);
  }

  return fOK;
}

static
FIXED_WIDE_INT(128)
dirty_to_binary(const char  *instring,
                uint32_t    &capacity,
                uint32_t    &digits,
                int32_t     &rdigits,
                uint64_t    &attr)
  {
  digits = 0;
  rdigits = 0;
  attr = 0;

  FIXED_WIDE_INT(128) value = 0;

  // We need to convert data.initial to an FIXED_WIDE_INT(128) value
  const char *p = instring;
  int sign = 1;
  bool ignore_zeroes = true;
  if( *p == '-' )
    {
    attr |= signable_e;
    sign = -1;
    p += 1;
    }
  else if( *p == '+' )
    {
    // We set it signable so that the instruction DISPLAY +1
    // actually outputs "+1"
    attr |= signable_e;
    p += 1;
    }

  //  We need to be able to handle
  //  123
  //  123.456
  //  123E<exp>
  //  123.456E<exp>
  //  where <exp> can be N, +N and -N
  //

  int rdigit_delta = 0;
  int exponent = 0;
  const char *exp = strchr(p, 'E');
  if( !exp )
    {
    exp = strchr(p, 'e');
    }
  if(exp)
    {
    exponent = atoi(exp+1);
    }

  // We can now calculate the value, and the number of digits and rdigits.

  // We trim off leading zeroes before the decimal point, and trailing zeroes
  // after a decimal point.

  const char *pend = exp;
  if( !exp )
    {
    pend = instring + strlen(instring);
    }

  const char *pdecimal = strchr(instring, symbol_decimal_point());
  if( pdecimal )
    {
    while( pend > instring && *(pend-1) == '0' )
      {
      pend -= 1;
      }
    }

  while(p < pend)
    {
    char ch = *p++;
    if( ch == symbol_decimal_point() )
      {
      rdigit_delta = 1;
      ignore_zeroes = false;
      continue;
      }
    if( ignore_zeroes && ch == '0' )
      {
      continue;
      }
    ignore_zeroes = false;
    if( ch < '0' || ch > '9' )
      {
      break;
      }
    digits += 1;
    rdigits += rdigit_delta;
    value *= 10;
    value += ch - '0';
    }

  if( exponent < 0 )
    {
    rdigits += -exponent;
    }
  else
    {
    while(exponent--)
      {
      if(rdigits)
        {
        rdigits -= 1;
        }
      else
        {
        digits += 1;
        value *= 10;
        }
      }
    }

  if( (int32_t)digits < rdigits )
    {
    digits = rdigits;
    }

  // We now need to calculate the capacity.

  unsigned int min_prec = wi::min_precision(value, UNSIGNED);
  if( min_prec > 64 )
    {
    // Bytes 15 through 8 are non-zero
    capacity = 16;
    }
  else if( min_prec > 32 )
    {
    // Bytes 7 through 4 are non-zero
    capacity = 8;
    }
  else if( min_prec > 16 )
    {
    // Bytes 3 and 2
    capacity = 4;
    }
  else if( min_prec > 8 )
    {
    // Byte 1 is non-zero
    capacity = 2;
    }
  else
    {
    // The value is zero through 0xFF
    capacity = 1;
    }

  value *= sign;

  // One last adjustment.  The number is signable, so the binary value
  // is going to be treated as twos complement.  That means that the highest
  // bit has to be 1 for negative signable numbers, and 0 for positive.  If
  // necessary, adjust capacity up by one byte so that the variable fits:

  if( capacity < 16 && (attr & signable_e) )
    {
    FIXED_WIDE_INT(128) mask
      = wi::set_bit_in_zero<FIXED_WIDE_INT(128)>(capacity * 8 - 1);
    if( wi::neg_p (value) && (value & mask) == 0 )
      {
      capacity *= 2;
      }
    else if( !wi::neg_p (value) && (value & mask) != 0 )
      {
      capacity *= 2;
      }
    }

  return value;
  }

static void
digits_from_int128( char                *ach,
                    cbl_field_t         *field,
                    uint32_t             desired_digits,
                    FIXED_WIDE_INT(128)  value128, // cppcheck-suppress unknownMacro
                    int32_t              rdigits)
  {
  if( value128 < 0 )
    {
    value128 = -value128;
    }

  // 'rdigits' are the number of rdigits in value128.

  int scaled_rdigits = get_scaled_rdigits(field);

  int i = field->data.rdigits;
  while( i<0 )
    {
    value128 = value128/10;
    i += 1;
    }

  // We take the digits of value128, and put them into ach.  We line up
  // the rdigits, and we truncate the string after desired_digits
  while(rdigits < scaled_rdigits)
    {
    value128 *= 10;
    rdigits += 1;
    }
  while(rdigits > scaled_rdigits)
    {
    value128 = value128 / 10;
    rdigits -= 1;
    }
  char conv[128];
  print_dec (value128, conv, SIGNED);
  size_t len = strlen(conv);

  if( len<desired_digits )
    {
    memset(ach, ascii_0, desired_digits - len);
    strcpy(ach+desired_digits - len, conv);
    }
  else
    {
    strcpy(ach, conv + len-desired_digits);
    }
  }

static
void
binary_initial( char *retval,
                cbl_field_t *field,
                FIXED_WIDE_INT(128) value,
                int drdigits)
  {
  // This routine returns an xmalloced buffer designed to replace the
  // data.initial member of the incoming field.  The 'retval' becomes the
  // binary representation of 'value' in the target machine's native endian
  // encoding.

  int scaled_rdigits = get_scaled_rdigits(field);

  int i = field->data.rdigits;
  while( i<0 )
    {
    value = value/10;
    i += 1;
    }

  // We take the digits of value, and put them into ach.  We line up
  // the rdigits, and we truncate the string after desired_digits
  while(drdigits < scaled_rdigits)
    {
    value *= 10;
    drdigits += 1;
    }
  while(drdigits > scaled_rdigits)
    {
    value = value / 10;
    drdigits -= 1;
    }

  switch(field->data.capacity())
    {
    tree type;
    case 1:
    case 2:
    case 4:
    case 8:
    case 16:
      type = build_nonstandard_integer_type ( field->data.capacity()
                                              * BITS_PER_UNIT, 0);
      native_encode_wide_int (type, value, PTRCAST(unsigned char, retval),
                              field->data.capacity());
      break;
    default:
      fprintf(stderr,
              "Trouble in binary_initial at %s() %s:%d\n",
              __func__,
              __FILE__,
              __LINE__);
      abort();
      break;
    }
  }

/*
 * Preconditions:
 *  1.  input is not NULL
 *  2.  type is numeric
 *  3.  input conforms to type (will fit, allows sign, etc.)
 *  4.  capacity set per PICTURE and USAGE, or
 *      type == FldLiteralN and data.capacity == 0
 *  5.  data_initial has been established with data.capacity() bytes, unless
 *      FldLiteralN, in which case we will malloc data.initial.
 *
 * Process:
 *  Convert input string to binary Host representation:
 *    FldFloat: as tree
 *    other (fixed point): as FIXED_WIDE_INT(128)
 *  Set etc union via assignment, cbl_field_data_t::operator=().
 *  That sets the correct member in the union and etc_type.
 *
 *  As of Mon Jan 5 13:32:32 2026, use gcc_assert for preconditions. A location
 *  is provided so diagnositics can be issued.  We may remove precondition
 *  verification from the caller and move error handling here.
 *
 *  Post condition:
 *    etc union holds Host numeric value.
 *    data.initial is NULL for error, else points to data.etc.
 */

void
cbl_field_t::encode_numeric( const char input[], cbl_loc_t loc ) {
  gcc_assert(input);
  gcc_assert(is_numeric(this) || type == FldNumericEdited);

  // The following are intended to test the preconditions....
  if( type == FldLiteralN ) {
    if( 0 < data.capacity() ) {
      error_msg(loc, "unexpected nonzero numeric literal capacity");
    }
    if( data.initial != nullptr ) {
      error_msg(loc, "unexpected initial value for numeric literal");
    }
  } else {
    if( 0 == data.capacity() ) {
      error_msg(loc, "unexpected zero capacity numeric nonliteral");
    }
  }

  gcc_assert(0 < data.capacity() || type == FldLiteralN);
  gcc_assert( data.initial == nullptr
              || type == FldLiteralN
              || data.capacity() <= strlen(data.initial)
              || 1 < codeset.stride() );

  if( type == FldFloat )
    {
    double d;
    int n;
    int erc = sscanf(input, "%lf%n", &d, &n);
    if( erc < 0 || size_t(n) != strlen(input) )
      {
      dbgmsg("%s: error: could not interpret '%s' of '%s' as a number",
             __func__, input + n, input);
      gcc_assert(false);
      }
    REAL_VALUE_TYPE value;
    real_from_string (&value, input);
    value = real_value_truncate (TYPE_MODE (float128_type_node), value);
    data = build_real(float128_type_node, value);
    // Turn that back into a REAL_VALUE_TYPE with
    // REAL_VALUE_TYPE readback_value = TREE_REAL_CST(data.etc.value);
    unsigned char *retval =
                        static_cast<unsigned char *>(xmalloc(data.capacity()));
    assert(retval);
    switch( data.capacity() )
      {
      case 4:
        value = real_value_truncate (TYPE_MODE (float32_type_node), value);
        native_encode_real(SCALAR_FLOAT_TYPE_MODE (float32_type_node), &value,
                            retval, 4, 0);
        break;
      case 8:
        value = real_value_truncate (TYPE_MODE (float64_type_node), value);
        native_encode_real(SCALAR_FLOAT_TYPE_MODE (float64_type_node), &value,
                            retval, 8, 0);
        break;
      case 16:
        // 'value' is already a truncated float128
        native_encode_real(SCALAR_FLOAT_TYPE_MODE (float128_type_node), &value,
                            retval, 16, 0);
        break;
      default:
        gcc_assert(false);
        break;
      }
    data.initial = reinterpret_cast<char *>(retval);
    }
  else
    {
    uint32_t l_capacity;
    uint32_t l_digits;
    int32_t  l_rdigits;
    uint64_t l_attr;
    // The following returned capacity is 1, 2, 4, 8, or 16, for the binary
    // value.
    FIXED_WIDE_INT(128)value = dirty_to_binary(input,
                                               l_capacity,
                                               l_digits,
                                               l_rdigits,
                                               l_attr);
    data = wide_int_to_tree(intTI_type_node, value);
    // turn that back into a FIXED_WIDE_INT with
    // wi::tree_to_wide_ref iii = wi::to_wide( data.etc.value );
    if( data.capacity() == 0 )
      {
      // It falls to us to establish these parameters:
      data.capacity(  l_capacity );
      data.digits   = l_digits;
      data.rdigits  = l_rdigits;
      attr         |= l_attr;
      data.initial = static_cast<char *>(xmalloc(data.capacity()));
      gcc_assert(data.initial);
      }
    else if( !(attr & quoted_e) )
      {
      // quoted_e at this point means numeric edited, which gets the initial
      // value verbatim.
      if( l_attr & signable_e && !(attr & signable_e) && value < 0)
        {
          if( type != FldNumericEdited || (data.picture && data.picture[0] != '-')) {
          error_msg(loc, "%qs has unsigned PICTURE but signed VALUE %qs",
                    this->name, data.original());
          }
        }

      if( data.digits && value != 0)
        {
        // We were supplied with parameters.  We now make sure they are
        // consistent.
        if( attr & scaled_e )
          {
          if( data.rdigits > 0 )
            {
            // This is like PIC PPP9999, with digits=4 and rdigits=3
            if( l_digits != static_cast<uint32_t>(l_rdigits) )
              {
              error_msg(loc, "The magnitude is too large");
              }
            else
              {
              // This is like PIC PP999, with digits=3 and rdigits=2
              if( data.digits + data.rdigits < l_digits )
                {
                error_msg(loc, "Too many significant digits");
                }
              else
                {
                // We know the abs(value) is less than 1, and we know that the
                // fractional part fits into (data.digits + data.rdigits) to
                // the right of the decimal point.  We need to make sure that
                // the top rdigits of value are zero.

                FIXED_WIDE_INT(128)tester = value;
                if( tester < 0 )
                  {
                  tester = - tester;
                  }
                // The final value will have data.digits + l_rdigits decimal
                // places.  Let's scale rvalue to that range, taking into
                // account that we already have l_rdigits of those places.
                tester *=
                     get_power_of_ten(data.digits + data.rdigits - l_rdigits);

                // In the case of PPP9999, tester needs to be between 1 and
                // 9999.  data.digits is 4, so....
                if( tester >= get_power_of_ten(data.digits) )
                  {
                  error_msg(loc, "The fractional part is too large");
                  }
                }
              }
            }
          else
            {
            // This is like PIC 999PP, with digits=3 and rdigits=-2
            if( data.digits-data.rdigits < l_digits )
              {
              error_msg(loc, "Too many leading digits");
              }
            // We need to make sure the bottom -rdigits places are zero:
            FIXED_WIDE_INT(128)v = value;
            for(int32_t i=0; i < -data.rdigits; i++)
              {
              if( v % 10 != 0)
                {
                error_msg(loc, "P-scaled digits are nonzero");
                break;
                }
              v = v / 10;
              }
            }
          }
        else if( !(attr & quoted_e) )
          {
          if( data.rdigits == 0 && l_rdigits > 0)
            {
            // This is a condition that the parser finds before we can:
            }
          if( data.rdigits && data.rdigits < l_rdigits )
            {
            // This is a condition that the parser finds before we can:
            }
          if( l_digits - l_rdigits > data.digits - data.rdigits )
            {
            // This error is caught earlier by validate_numeric_edited
            if( type != FldNumericEdited )
              {
              error_msg(loc, "VALUE has too many integer digits");
              }
            }
          }
        }
      }

    char *retval;
    if( data.initial )
      {
      retval = const_cast<char *>(data.initial);
      }
    else
      {
      retval = static_cast<char *>(xmalloc(data.capacity()));
      data.initial = retval;
      }

    switch(type)
      {
      case FldNumericBin5:
      case FldIndex:
      case FldLiteralN:
        {
        binary_initial(retval, this, value, l_rdigits);
        break;
        }
      case FldNumericBinary:
        {
        binary_initial(retval, this, value, l_rdigits);
        if( attr & big_endian_e )
          {
          if(!BYTES_BIG_ENDIAN)
            {
            // The target is little-endian, so we have to swap our value to make
            // it big-endian.
            std::reverse(retval, retval + data.capacity());
            }
          }
        break;
        }
      case FldPacked:
        {
        char *pretval = retval;
        char ach[128];

        bool negative;
        if( value < 0 )
          {
          negative = true;
          value = -value;
          }
        else
          {
          negative = false;
          }

        // For COMP-6 (flagged by packed_no_sign_e), the number of required
        // digits is twice the capacity.

        // For COMP-3, the number of digits is 2*capacity minus 1, because the
        // the final "digit" is a sign nybble.

        size_t ndigits =   (attr & packed_no_sign_e)
                         ? data.capacity() * 2
                         : data.capacity() * 2 - 1;

        digits_from_int128(ach, this, ndigits, value, l_rdigits);

        const char *digits = ach;
        for(size_t i=0; i<ndigits; i++)
          {
          if( !(i & 0x01) )
            {
            *pretval    = ((*digits++) & 0x0F)<<4;;
            }
          else
            {
            *pretval++ += (*digits++) & 0x0F;
            }
          }
        if( !(attr & packed_no_sign_e) )
          {
          // This is COMP-3, so put in a sign nybble
          if( attr & signable_e )
            {
            if( negative )
              {
              *pretval++ += 0x0D;   // Means signable and negative
              }
            else
              {
              *pretval++ += 0x0C;   // Means signable and non-negative
              }
            }
          else
            {
            *pretval++ += 0x0F;     // Means not signable
            }
          }
        break;
        }

      case FldNumericDisplay:
        {
        // We are going to take the numerical value and convert it to the form
        // specified by the attributes, digits, and rdigits.

        char *pretval = retval;
        char ach[128];

        bool negative;
        if( value < 0 )
          {
          negative = true;
          value = - value;
          }
        else
          {
          negative = false;
          }
        digits_from_int128(ach, this, data.digits, value, l_rdigits);
        const char *digits = ach;
        if(    (attr & signable_e)
            && (attr & separate_e)
            && (attr & leading_e ) )
          {
          // This zoned decimal value is signable, separate, and leading.
          if( negative )
            {
            *pretval++ = ascii_minus;
            }
          else
            {
            *pretval++ = ascii_plus;
            }
          }
        for(size_t i=0; i<data.digits; i++)
          {
          // Start by assuming it's an value that can't be signed
          *pretval++ = ascii_0 + ((*digits++) & 0x0F);
          }
        if(     (attr & signable_e)
            &&  (attr & separate_e)
            && !(attr & leading_e ) )
          {
          // The value is signable, separate, and trailing
          if( negative )
            {
            *pretval++ = ascii_minus;
            }
          else
            {
            *pretval++ = ascii_plus;
            }
          }
        if(     (attr & signable_e)
            && !(attr & separate_e) )
          {
          // The value is signable and internal;
          char *sign_loc;
          if( attr & leading_e )
            {
            // The sign is in the first character
            sign_loc = retval;
            }
          else
            {
            // The sign is in the final character
            sign_loc = retval + char_capacity() - 1;
            }
          if( negative )
            {
            // We have to convert the very first digit into the negative flag
            const charmap_t *charmap = __gg__get_charmap(codeset.encoding);
            if( charmap->is_like_ebcdic() )
              {
              if( *sign_loc == ascii_zero )
                {
                /* When EBCDIC '0' is 0xF0.  The negative flag version is 0xD0,
                   which is right left brace.  */
                *sign_loc = ascii_rbrace;
                }
              else
                {
                /* EBCDIC '1' through '9' is 0xF1 through 0xF9, and they need
                   to be converted to 0xD0 through 0xD9.  */
                *sign_loc = (*sign_loc - ascii_zero) + ascii_J-1;
                }
              }
            else
              {
              *sign_loc = (*sign_loc - ascii_zero) + ascii_p;
              }
            }
          }
        // It's at this point we convert to the target encoding:
        size_t retval_length = pretval - retval;
        if( retval_length != char_capacity() ) {
          cbl_errx( "%s: %s %lu %s %lu",
                    name,
                    "retval_length",
                    (unsigned long)retval_length,
                    "!= char_capacity()",
                    (unsigned long)char_capacity());
        }
        gcc_assert(retval_length == char_capacity());
        size_t nbytes;
        const char *converted = __gg__iconverter(DEFAULT_SOURCE_ENCODING,
                                                 codeset.encoding,
                                                 retval,
                                                 retval_length,
                                                 &nbytes);
        if( nbytes != data.capacity() ) {
          cbl_errx( "%s: nbytes %lu %s %lu",
                    name,
                    (unsigned long)nbytes,
                    "!= data.capacity()",
                    (unsigned long)data.capacity());
        }
        gcc_assert(nbytes == data.capacity());
        memcpy(retval, converted, data.capacity());
        break;
        }

      case FldNumericEdited:
        {
        if( attr & quoted_e )
          {
          // What the programmer says the value is, the value stays, no
          // matter how weird it might be.
          }
        else
          {
          // It's not a quoted string, so we use data.value:
          bool negative;
          if( value < 0 )
            {
            negative = true;
            value = -value;
            }
          else
            {
            negative = false;
            }

          char ach[128];
          memset(ach, 0, sizeof(ach));
          memset(retval, 0, data.capacity());

          if( (attr & blank_zero_e) && value == 0 )
            {
            memset( retval,
                    ascii_space,
                    data.capacity());
            }
          else
            {
            digits_from_int128(ach,
                               this,
                               data.digits,
                               value,
                               l_rdigits);

            // __gg__string_to_numeric_edited operates in ASCII space:
            char *expanded = expand_picture(data.picture);
            if( type == FldNumericEdited )
              {
              expanded = expand_expanded(expanded);
              }
            __gg__string_to_numeric_edited( reinterpret_cast<char *>(retval),
                                            ach,
                                            negative,
                                            expanded);
            free(expanded);
            // So now we convert it to the target encoding:
            size_t nbytes;
            const char *converted = __gg__iconverter(DEFAULT_SOURCE_ENCODING,
                                                     codeset.encoding,
                                                     retval,
                                                     char_capacity(),
                                                     &nbytes);
            memcpy(retval, converted, nbytes);
            }
          }
        break;
        }

      default:
        cbl_errx( "%s:%d: type %s, who woulda thunk?",
                  __func__, __LINE__, cbl_field_type_str(type) );
        gcc_assert(false);
        break;
      }
    }
  gcc_assert(data.etc_type != cbl_field_data_t::no_value_e);
}

size_t parse_error_inc();

bool // true if error reported
cbl_field_t::report_invalid_initial_value(const cbl_loc_t& loc) const {

  if( ! data.original() ) return false;

  const auto nerr = parse_error_count();

  auto orig = data.original();

  auto fig = cbl_figconst_of(orig);

  // numeric orig value
  if( is_numeric(type) ) {
    if( has_attr(quoted_e) ) {
      error_msg(loc, "numeric type %s VALUE '%s' requires numeric VALUE",
               name, orig);
      return true;
    }
    if( ! (fig == normal_value_e || fig == zero_value_e)  ) {
        error_msg(loc, "numeric type %s VALUE '%s' requires numeric VALUE",
                 name, cbl_figconst_str(fig));
        return true;
      }

    switch( type ) {
    case FldIndex:
    case FldNumericBin5:
      if( data.digits == 0 ) {
        // We are dealing with a pure binary type.  If the capacity is
        // 8 or more, we need do no further testing because we assume
        // everything fits.
        if( data.capacity() < 8 ) {
          const char *p = strchr(orig, symbol_decimal_point());
          if( p && atoll(p+1) != 0 ) {
            error_msg(loc, "integer type %s VALUE '%s' "
                     "requires integer VALUE",
                     name, orig);
          } else {
            // Calculate the maximum possible value that a binary with this
            // many bytes can hold
            size_t max_possible_value;
            max_possible_value = 1;
            max_possible_value <<= data.capacity()*8;
            max_possible_value -= 1;
            if( attr & signable_e )
              {
                // Because it is signable, we divide by two to account for the
                // sign bit:
                max_possible_value >>= 1;
              }
            // Pick up the given VALUE
            size_t candidate;
            if( *orig == '-' ) {
              // We care about the magnitude, not the sign
              if( !(attr & signable_e) ){
                error_msg(loc, "integer type %s VALUE '%s' "
                         "requires a non-negative integer",
                         name, orig);
              }
              candidate = atoll(orig+1);
            }
            else {
              candidate = (size_t)atoll(orig);
            }
            if( candidate > max_possible_value ) {
              error_msg(loc, "integer type %s VALUE '%s' "
                       "requires an integer of magnitude no greater than %zu",
                       name, orig, max_possible_value);
            }
          }
        }
      }
      break;
    case FldFloat:
      break;
    default:
      if( ! has_attr(scaled_e) ) {
        /*
         * Check fraction for excess precision
         */
        const char *p = strchr(orig, symbol_decimal_point());
        if( p ) {
          auto pend = std::find(p, p + strlen(p), 0x20);
          int n = std::count_if( ++p, pend, isdigit );

          if( data.precision() < n) {
            if( 0 == data.rdigits ) {
              error_msg(loc, "integer type %s VALUE '%s' requires integer VALUE",
                       name, orig);
            } else {
              auto has_exponent = std::any_of( p, pend,
                                               []( char ch ) {
                                                 return TOUPPER(ch) == 'E';
                                               } );
              if( !has_exponent && data.precision() < pend - p ) {
                error_msg(loc, "%s cannot represent VALUE %qs exactly (max %c%ld)",
                          name, orig, '.', (long)(pend - p));
              }
            }
          }
        } else {
          p = orig + strlen(orig);
        }

        /*
         * Check magnitude, whether or not there's a decimal point.
         */
        // skip leading zeros
        auto first_digit = std::find_if( orig, p,
                                         []( char ch ) {
                                           return ch != '0'; } );
        // count remaining digits, up to the decimal point
        auto n = std::count_if( first_digit, p, isdigit );
        if( data.ldigits() < n ) {
          error_msg(loc, "numeric %s VALUE '%s' holds only %u digits",
                   name, orig,
                   data.digits);
        }
      }
      break;
    } // end type switch for normal string orig value
    return nerr < parse_error_count();
  } // end numeric
  assert( ! is_numeric(type) );

  // consider all-alphabetic
  if( has_attr(all_alpha_e) ) {
    bool is_alpha_only = fig != zero_value_e;

    if( fig == normal_value_e && ! has_attr(hex_encoded_e)) {
      // Test the input, not the converted initial value
      is_alpha_only = std::none_of( orig, orig + strlen(orig),
                                    []( char ch ) {
                                      return
                                        ISPUNCT(ch) ||
                                        ISDIGIT(ch); } );
    }
    /*
     * This is overspecific: It catches numeric literal VALUE for all_alpha_e\
     *  only.
     * The general error is:
     * - alphanumeric type
     * - data.initial is all spaces (based on PICTURE)
     * - data.original() is numeric or data.etc_type == value_e
     * - quoted_e clear, of course
     *
     * This happens because VALUE was captured as a cce and stored in
     * data.original for encode_numeric.  But encode_numeric was never called
     * because it's not a numeric field.
     *
     * It is also insufficient.  It does not deal with VALUE LENGTH OF.
     */
    if( is_alpha_only ) {
      charmap_t *charmap = __gg__get_charmap(codeset.encoding);
      auto spc = charmap->mapped_character(ascii_space);
      bool spacey = std::all_of( data.initial,
                                 data.initial + char_capacity(),
             [spc]( char ch ) { return static_cast<cbl_char_t>(ch) == spc; } );
      if( spacey ) {
        if( ISDIGIT(orig[0]) || orig[0] == '-' || orig[0] == '+' ) {
          gcc_assert( ! has_attr(quoted_e) );
          is_alpha_only = false; // alpha field supplied with VALUE numeric
        }
      }
    }

    if( ! is_alpha_only ) {
      error_msg(loc, "alpha-only %s VALUE '%s' contains non-alphabetic data",
               name, fig == zero_value_e? cbl_figconst_str(fig) : orig);

      auto pend = orig + strlen(orig);
      auto p = std::find_if( orig, pend,
                             []( char ch ) { return ! ISALPHA(ch); } );
      dbgmsg("%zu nonalpha '%.*s'", pend - p, int(pend - p), p);
    }
  }

  return nerr < parse_error_count();
}

// Return the field representing the subscript whose literal value
// exceeds the OCCURS clause for that dimension, else NULL if all
// literals are in bounds.
const cbl_field_t *
literal_subscript_oob( const cbl_refer_t& r, size_t& isub /* output */)  {
  // Verify literal subscripts if dimensions are correct.
  size_t ndim(dimensions(r.field));
  if( ndim == 0 || ndim != r.nsubscript() ) return nullptr;
  std::deque<cbl_field_t *> dims(1, r.field);
  if( ! is_table(dims[0]) ) dims.clear();

  // dims is a vector of fields representing the dimensions, starting topmost.
  cbl_field_t *parent;
  for( auto f = r.field; (parent = parent_of(f)) != nullptr; f = parent ) {
    if( parent != symbol_redefines(f) ) {
      if( is_table(parent) ) {
        dims.push_front(parent);
      }
    }
  }

  assert(dims.size() == ndim);

  /*
   * For each subscript, if it is a literal, verify it is in bounds
   * for the corresponding dimension.  Return the first subscript not
   * meeting those criteria, if any.
   */
  for( isub=0; isub < ndim; isub++ ) {
    const auto& subscript = r.subscripts[isub];
    const auto& occurs = dims[isub]->occurs;

    if( ! occurs.subscript_ok(subscript.field) ) {
      break; // found one
    }
  }

  return isub == ndim? nullptr : dims[isub];
}

size_t
cbl_refer_t::subscripts_set( const std::list<cbl_refer_t>& subs ) {
  subscripts.clear();
  std::copy( subs.begin(), subs.end(), std::back_inserter(subscripts) );
  return dimensions(field);
}

const char *
cbl_refer_t::str() const {
  static char subscripts_l[64];
  sprintf(subscripts_l, "(%u of " HOST_SIZE_T_PRINT_UNSIGNED " dimensions)",
          nsubscript(), (fmt_size_t)dimensions(field));
  char *output = xasprintf("%s %s %s",
                           field? field_str(field) : "(none)",
                           0 < dimensions(field)? subscripts_l : "",
                           is_refmod_reference()? "(refmod)" : "" );
  return output;
}
const char *
cbl_refer_t::name() const {
  if( prog_func ) return prog_func->name;
  char *output = xasprintf("%s", field? field->name : "(none)" );
  return output;
}

const char *
cbl_refer_t::deref_str() const {
  std::vector<char> dimstr(nsubscript() * 16, '\0');
  dimstr.at(0) = '(';
  auto p = dimstr.begin() + 1;

  if( !field ) return name();

  for( const auto& sub : subscripts ) {
    auto initial = sub.field->data.initial ? sub.field->data.initial : "?";
    size_t len = dimstr.end() - p;
    p += snprintf( &*p, len, "%s ", initial );
  }
  if( ! subscripts.empty() ) {
    *--p = ')';
  }
  char *output = xasprintf("%s%s", field->name, dimstr.data());
  return output;
}

// Evaluate subscripts before any corresponding field changes.
void
save_subscripts( cbl_refer_t& refer )
{
  for( auto& subscript : refer.subscripts ) {
    if( is_literal(subscript.field) ) continue;
    cbl_refer_t saved(subscript.loc,
                      new_temporary(FldNumericBin5, nullptr, signable_e));
    parser_move(saved, subscript);
    subscript = saved;
  }
}

struct move_corresponding_field {
  cbl_refer_t tgt, src;

  move_corresponding_field( const cbl_refer_t& tgt, const cbl_refer_t& src )
    : tgt(tgt), src(src) {}

  void operator()( corresponding_fields_t::const_reference elem ) {
    if( elem.second == 0 ) return;
    src.field = cbl_field_of(symbol_at(elem.first));
    tgt.field = cbl_field_of(symbol_at(elem.second));

    if( yydebug ) {
      dbgmsg("move_corresponding:%d: SRC: %3" GCC_PRISZ "u %s", __LINE__,
            (fmt_size_t)elem.first, src.str());
      dbgmsg("move_corresponding:%d:   to %3" GCC_PRISZ "u %s", __LINE__,
            (fmt_size_t)elem.second, tgt.str());
    }

    parser_move(tgt, src);
  }
};

bool
move_corresponding( cbl_refer_t& tgt, cbl_refer_t& src )
{
  assert(tgt.field && src.field);
  assert(tgt.field->type == FldGroup);
  assert(src.field->type == FldGroup);

  corresponding_fields_t pairs = corresponding_move_fields( src.field,
                                                            tgt.field );
  if( pairs.empty() ) return false;

  save_subscripts(src);
  save_subscripts(tgt);

  std::for_each( pairs.begin(), pairs.end(),
                 move_corresponding_field(tgt, src) );
  return true;
}

static cbl_field_type_t
effective_type( const cbl_refer_t& r ) {
  auto type = r.field->type;
  if( type == FldNumericDisplay && r.is_refmod_reference() ) {
    type = FldAlphanumeric;
  }
  return type;
}

bool
valid_move( const cbl_refer_t& tgt_ref, const cbl_refer_t& src_ref )
{
  const cbl_field_t *tgt = tgt_ref.field, *src = src_ref.field;

    // This is the base matrix of allowable moves.  Moves from Alphanumeric are
    // modified based on the attribute bit all_alpha_e, and moves from Numeric
    // types to Alphanumeric and AlphanumericEdited are allowable when the
    // Numeric type is integer, and not allowed when the type has digits to the
    // right of the decimal point.

    // Note that the ordering of elements in this matrix has to match the
    // ordering of the symbols.h elements in enum cbl_field_type_t.

    static const unsigned char matrix[FldLiteralN+1][FldLiteralN+1] = {
        // src down, tgt across
        //I  G  A  B  F  P  5 ND NE AE LA LN
        { 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, },  // FldInvalid
        { 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, },  // FldGroup
        { 0, 1, 1, 8, 8, 8, 8, 8, 8, 1, 0, 0, },  // FldAlphanumeric
        { 0, 1, 6, 1, 1, 1, 1, 1, 1, 2, 0, 0, },  // FldNumericBinary  (numeric)
        { 0, 1, 0, 1, 1, 1, 1, 1, 1, 0, 0, 0, },  // FldFloat
        { 0, 1, 6, 1, 1, 1, 1, 1, 1, 2, 0, 0, },  // FldPacked         (numeric)
        { 0, 1, 6, 1, 1, 1, 1, 1, 1, 2, 0, 0, },  // FldNumericBin5    (numeric)
        { 0, 1, 6, 1, 1, 1, 1, 1, 1, 2, 0, 0, },  // FldNumericDisplay (numeric)
        { 0, 1, 4, 1, 1, 1, 1, 1, 1, 1, 0, 0, },  // FldNumericEdited
        { 0, 1, 1, 0, 0, 0, 0, 0, 0, 1, 0, 0, },  // FldAlphaEdited
        { 0, 1, 1, 0, 0, 0, 0, 0, 8, 1, 0, 0, },  // FldLiteralA
        { 0, 1, 6, 1, 1, 1, 1, 1, 1, 2, 0, 0, },  // FldLiteralN       (numeric)
    };
  static_assert(sizeof(matrix[0]) == COUNT_OF(matrix[0]),
                "matrix should be square");

  for( auto field : { src, tgt } ) {
    switch(field->type) {
    case FldClass:
    case FldConditional:
    case FldIndex:
    case FldSwitch:
    case FldDisplay:
    case FldPointer:
      return false;
    // parser should not allow the following types here
    case FldForward:
    default:
      if( sizeof(matrix[0]) < field->type ) {
        cbl_internal_error("logic error: MOVE %s %s invalid type:",
                           cbl_field_type_str(field->type), field->name);
      }
      break;
    }
  }

  assert(tgt->type < sizeof(matrix[0]));
  assert(src->type < sizeof(matrix[0]));

  if( tgt->type != FldGroup ) {
    if( ! is_numericish(effective_type(tgt_ref)) ) {
      if( is_numeric(effective_type(src_ref)) ) {
        if( 0 < src_ref.field->data.rdigits ) {
          dbgmsg("%s:%d: src not integer %s, %s rdigits=%d", __func__, __LINE__,
                 cbl_field_type_str(src->type), cbl_field_type_str(tgt->type),
                 src_ref.field->data.rdigits);
          dbgmsg("%s:%d: %s", __func__, __LINE__, field_str(src));
          return false;
        }
      }
    }
  }
  /*
   * 8.4.3.3.3 Syntax rules
   * A refmod may apply to:
   * "a numeric data item of usage display or national that is not subordinate
   * to a strongly-typed group item,"
   *
   * 8.4.3.3.4 General rules
   *
   * "If the data item referenced by identifier-1 is explicitly or implicitly
   * described as usage DISPLAY and its category is other than alphanumeric,
   * identifier-1 is operated upon for purposes of reference modification as if
   * it were redefined as a data item of class and category alphanumeric of the
   * same size as the data item referenced by identifier-1."
   */

  // A value of zero  means the move is prohibited.
  // The 1 bit means the move is allowed
  // The 2 bit means the move is allowed if the source has zero rdigits,
  //                                               or is P-scaled
  // The 4 bit means the move is allowed if dest   all_alpha_e is off.
  // The 8 bit means the move is allowed if source all_alpha_e is off.

  bool retval = false;
  bool nofraction = src->data.rdigits == 0 || src->has_attr(scaled_e);
  bool alphabetic = tgt->has_attr(all_alpha_e);
  bool src_alpha =  src->has_attr(all_alpha_e);

  switch( matrix[ effective_type(src_ref) ] [ effective_type(tgt_ref) ] )
    {
    case 0:
      if( src->type == FldLiteralA && is_numericish(tgt) && !is_literal(tgt) ) {
        // Allow if input string is an integer.
        const char *p = src->data.original(), *pend = p + strlen(src->data.original());
        if( (p[0] == ascii_plus) || (p[0] == ascii_minus) ) p++;
        retval = std::all_of( p, pend, isdigit );
        if( yydebug && ! retval ) {
          auto bad = std::find_if( p, pend,
                                   []( char ch ) { return ! ISDIGIT(ch); } );
          dbgmsg("%s:%d: offending character '%c' at position "
                 HOST_SIZE_T_PRINT_UNSIGNED,
                 __func__, __LINE__, *bad, (fmt_size_t)(bad - p));
        }
      }
      break;
    case 1:
      retval = true;
      break;
    case 2:
      retval = nofraction;
      break;
    case 4:
      retval = !alphabetic;
      break;
    case 6:
      retval = nofraction && !alphabetic;
      break;
    case 8:
      retval = !src_alpha;
      break;
    default:
      dbgmsg("%s:%d: matrix at %s, %s is %d", __func__, __LINE__,
            cbl_field_type_str(src->type), cbl_field_type_str(tgt->type),
            matrix[src->type][tgt->type]);
      gcc_unreachable();
    }

  if( retval && src->has_attr(embiggened_e) ) {
    if( is_numeric(tgt) && tgt->data.capacity() < src->data.capacity() ) {
      dbgmsg("error: source no longer fits in target");
      return false;
    }
  }

  return retval;
}

bool
valid_picture( enum cbl_field_type_t type, const char picture[] )
{
  switch(type) {
  case FldInvalid:
  case FldGroup:
  case FldLiteralA:
  case FldLiteralN:
  case FldClass:
  case FldConditional:
  case FldForward:
  case FldIndex:
  case FldSwitch:
  case FldDisplay:
  case FldPointer:
    // These types don't take pictures; the grammar shouldn't call the function.
    dbgmsg("%s:%d: no polaroid: %s", __func__, __LINE__, cbl_field_type_str(type));
    return false;
  case FldNumericBinary:
  case FldFloat:
  case FldNumericBin5:
  case FldPacked:
    // Validated in scan.l.
    return true;
  case FldAlphanumeric:
    // Cannot be all As or all 9s.
    return !( memall(picture, 'A') || memall(picture, '9') );
  case FldNumericDisplay:
    // Must have A or X and B, 0, or /.
    return match(picture, "[AX]") && match(picture, "[B0/]");
  case FldNumericEdited:
  case FldAlphaEdited:
   break;
  }
  assert(type == FldNumericEdited );

  // Must contain at least one 0, B, /, Z, *, +, (comma), ., –, CR, DB, or cs.
  if( ! match( picture, "[$0B/Z*+.,+–]|DB$|CR$" ) ) {
    return false;
  }

  return true;
}

uint32_t
type_capacity( enum cbl_field_type_t type, uint32_t digits )
{
    switch(type) {
    case FldInvalid:
    case FldGroup:
    case FldAlphanumeric:
    case FldNumericDisplay:
    case FldNumericEdited:
    case FldAlphaEdited:
    case FldClass:
    case FldConditional:
    case FldForward:
    case FldIndex:
    case FldSwitch:
    case FldDisplay:
    case FldPointer:
        return digits;
    case FldFloat:
    case FldNumericBinary:
    case FldNumericBin5:
    case FldLiteralA:
    case FldLiteralN:
        break;
    case FldPacked:
        return (digits+2)/2;  // one nybble per digit + a sign nybble
    }

    static const struct sizes_t {
      std::pair<uint32_t, uint32_t> bounds;
      size_t size;
      sizes_t( uint32_t first, uint32_t last, uint32_t size )
	: bounds(first, last), size(size)
      {}
    } sizes[] = {
      { 1,  4,  2 },
      { 5,  9,  4 },
      {10, 18,  8 },
      {19, 38, 16 },
    }, *esizes = sizes + COUNT_OF(sizes);

    auto psize = std::find_if( sizes, esizes,
			  [digits]( sizes_t sizes ) {
			    return sizes.bounds.first <= digits
                                                      && digits <= sizes.bounds.second;
			  } );
    if( psize != esizes ) return psize->size;

    dbgmsg( "%s:%d: invalid size %u for type %s", __func__, __LINE__,
           digits, cbl_field_type_str(type) );

    return digits;
}

typedef char hex_pair_t[2];

class scan_hex {
public:
  unsigned char operator()( const hex_pair_t input ) {
    static char buffer[ sizeof(hex_pair_t) + 1 ] = "";

    memcpy( buffer, input, sizeof(buffer) - 1 );
    unsigned int x;
    sscanf( buffer, "%x", &x );
    return x;
  }
};

/*
 * Convert hexadecimal string to ASCII, e.g. X'434154' to "CAT".
 */
char *
hex_decode( const char input[] ) {
  const size_t len = strlen(input);
  assert( 0 == len % 2 );

  auto output = static_cast<char *>(xcalloc( 1, 1 + len / 2 ));
  auto beg = reinterpret_cast<const hex_pair_t*>(input + 0),
       end = reinterpret_cast<const hex_pair_t*>(input + len);
  std::transform( beg, end, output, scan_hex() );
  return output;
}

// input: H'[[:xdigit:]]+', for GnuCOBOL
char *
hex2numstr( const char input[] ) {
  char q;
  long unsigned int value;

  int n = sscanf(++input, "%c%" GCC_PRISZ "x%c", &q, &value, &q);
  assert(n == 3 && (q == '\'' || q == '"'));

  return xasprintf("%lu", value);
}

/*
 * Verify unique procedure reference.
 *
 * Section and paragraph names need not be unique unless they are
 * referenced, for example by PERFORM.
 *
 * When a program contains sections, a paragraph can be referenced
 * without qualification if it's unique within the current section or
 * globally.  Else <para> OF <sect> is required. That means the
 * validity of a reference depends on location of reference, which is
 * why order matters. (We can't use line number because the Cobol text
 * could be all on one line.)
 *
 * We maintain a map of referenceable {section,paragraph} pairs, with
 * a count. A count of 1 means it's globally unique.
 *
 * For local calls, we maintain a multimap of sections (whose names might
 * not be unique) in order of appearance.  For each section, we have a
 * set of paragraph names defined by the section, and a count, plus a
 * list of references: {section,paragraph} names used by PERFORM or
 * similar.
 *
 * To determine if a call is valid:
 *   For each key {section}:
 *     for each reference:
 *       Local: if section is empty or matches the key, the call is valid if
 *          if the paragraph name is unique within section:
 *            valid if count == 1
 *       Global: valid if {section,paragraph} is unique in the global map
 *
 * Line numbers are just decoration.
 */

bool
procref_base_t::operator<( const procref_base_t& that ) const {
  int result = strcasecmp(section(), that.section());

  if( result == 0 ) {
    return strcasecmp(paragraph(), that.paragraph()) < 0;
  }
  return result < 0;
}

bool
procref_base_t::operator==( const procref_base_t& that ) const {
  return
    0 == strcasecmp(section(), that.section()) &&
    0 == strcasecmp(paragraph(), that.paragraph());
}

class procdef_t : public procref_base_t {
  size_t isym;
public:
  procdef_t( const char *section, const char *paragraph, size_t isym )
    : procref_base_t(section, paragraph)
    , isym(isym)
  {
    assert(isym);
  }
  explicit procdef_t( const procref_base_t& ref )
    : procref_base_t(ref)
    , isym(0)
  {}

  bool operator<( const procdef_t& that ) const {
    return procref_base_t(*this) < procref_base_t(that);
  }

  cbl_label_t * label_of() const {
    return isym == 0? NULL : cbl_label_of(symbol_at(isym));
  }
};

/*
 * Use a namespace to define sets of names.  Use relational algebra to
 * determine uniqueness or ambiguity of each PERFORM reference.
 */
namespace match_proc {
  std::string
  lcase( std::string name ) {
    std::transform(name.begin(), name.end(), name.begin(), ftolower);
    return name;
  }

  // PERFORM targets are captured by parser
  struct stmt_t {
    int line;
    size_t curr;  // current section of the PERFORM statement, else 0
    struct tgt_t {
      std::string name, qual;
      bool empty() const { return name.empty(); }
      bool operator==(const tgt_t& that) const {
        return name == that.name && qual == that.qual;
      }
      tgt_t lcase() const {
        tgt_t output{ match_proc::lcase(name), match_proc::lcase(qual) };
        return output;
      }
    };
    std::pair<tgt_t, tgt_t> tgts;

    stmt_t() : line(0), curr(0) {}
    stmt_t( int line, size_t isym,
            std::string name,
            const char qual[] )
      : line(line), curr(isym)
    {
      tgts.first = tgt_t{name, qual? std::string(qual) : std::string() };
    }
    stmt_t& thru( std::string name, const char qual[] ) {
      tgts.second = tgt_t{name, qual? std::string(qual) : std::string() };
      return *this;
    }
    struct found_t {
      size_t n, isym;
      found_t() : n(0), isym(0) {}
      found_t(size_t n, size_t isym) : n(n), isym(isym) {}
    };
    void error(const cbl_loc_t& loc,
               const tgt_t&tgt,
               const found_t& found) const
    {
      const char *clause = tgt == tgts.first? "" : "THRU ";
      assert( 1 != found.n );
      const char *status = found.n == 0? "procedure not found" : "ambiguous reference";

      error_msg(loc, "%s: PERFORM %s%s", status, clause, tgt.name.c_str());
    }
  };

  struct sect_t {
    size_t isym;
    std::string name;
    sect_t( size_t isym ) : isym(isym) {
      auto L = cbl_label_of(symbol_at(isym));
      name = lcase(L->name);
    }
    bool operator<( const sect_t& that ) const {
      return name < that.name;
    }
    const sect_t& ambiguous() {
      isym = 0;
      return *this;
    }
    bool is_unique() const {
      return isym != 0;
    }
  };

  struct para_t {
    size_t isym, parent;
    std::string name;
    para_t( size_t isym ) : isym(isym) {
      auto L = cbl_label_of(symbol_at(isym));
      parent = L->parent;
      name = lcase(L->name);
    }
    bool operator<( const para_t& that ) const {
      if( name == that.name ) {
        return parent < that.parent;
      }
      return name < that.name;
    }
    const para_t& ambiguous() {
      isym = 0;
      return *this;
    }
    std::string parent_name() const {
      if( ! parent ) return std::string();
      const auto f = cbl_label_of(symbol_at(parent));
      return lcase(f->name);
    }
  };

  class procedures_t {
    std::set<sect_t> sects;
    std::set<para_t> paras;
    friend bool statements_verify();
    template <typename T>
    // If the element name is not unique, set its isym to 0 so it can't be referenced.
      static void update_set( T& names, size_t isym ) {
        auto p = names.insert(isym);
        if( ! p.second ) {
          auto ambig = *p.first;
          names.erase(p.first);
          p = names.insert(ambig.ambiguous());
          assert(p.second);
        }
      }
  public:
    procedures_t( size_t program ) {
      // find sections and paragraphs
      for( symbol_elem_t *e = symbols_begin(program+1);
          e < symbols_end() && e->program == program; e++ ) {
          if( e->type == SymLabel ) {
          const auto& L = *cbl_label_of(e);
          auto isym = e - symbols_begin();
          switch(L.type) {
          case LblSection:
            update_set(sects, isym);
            break;
          case LblParagraph:
            update_set(paras, isym);
            break;
          default:
            continue;
          }
        }
      }
      // insert paragraph procedures
      struct stat_t {
        size_t n, isym;
        stat_t() : n(0), isym(0) {}
        stat_t update( size_t isym ) {
          this->isym = this->isym == 0 ? isym : std::min(this->isym, isym);
          n++;
          return *this;
        }
      };
      // insert section procedures
      std::map<sect_t, stat_t> nsects;
      for( const auto& sect : sects ) {
        auto& stat = nsects[sect];
        stat.update( sect.isym );
      }
    }

    stmt_t::found_t
    find( const stmt_t& stmt, const stmt_t::tgt_t& tgt ) {
      if( tgt.empty() ) return stmt_t::found_t();
      std::string curr ( lcase( cbl_label_of(symbol_at(stmt.curr))->name ) );
      std::set<para_t> matched;

      // Match a paragraph name tgt.proc within curr, the current section.
      std::copy_if(paras.cbegin(), paras.cend(),
                   std::inserter(matched, matched.begin()),
                   [curr, tgt](const auto& para) {
                     return match_in_section(para, tgt, curr);
                   });
      // Match a section name if unqualified and unique.
      if( matched.empty() && tgt.qual.empty() ) {
        // target does not name a paragraph
        if( std::none_of(paras.cbegin(), paras.cend(),
                         [tgt](const auto& para) {
                           return match_any_paragraph(para, tgt);
                         }) ) {
          // target may name a section
          if( ! sects.empty() ) {
            auto fake = *sects.begin();
            fake.isym = 0;
            fake.name = tgt.name;
            auto p = sects.find(fake); // matches by name only, not isym
            if( p != sects.end() && p->is_unique()) {
              para_t para( p->isym );
              matched.insert(para);
            }
          }
        }
      }
      if( matched.empty() ){
        // Match a paragraph or section anywhere in the program.
        std::copy_if(paras.cbegin(), paras.cend(),
                     std::inserter(matched, matched.begin()),
                     [tgt](const auto& para) {
                       return match(para, tgt);
                   });
      };

      size_t n = matched.size();
      stmt_t::found_t found = {n, 0};
      if( n ) {
        const para_t& para(*matched.begin());
        found.isym = para.isym;
        if( yydebug && 1 < n ) {
          for( const auto& para : matched ) {
            fprintf(stderr, "procedures_t::find:%d: ambig: %s of #%lu, %s\n", __LINE__,
                    para.name.c_str(), (unsigned long)para.parent,
                    para.parent_name().c_str());
          }
        }
      }
      return found;
    }
  protected:
    static bool match_in_section( const para_t& para,
                                  const stmt_t::tgt_t& tgt,
                                  const std::string& curr )
    {
      return para.name == tgt.name && para.parent_name() == curr
        &&   (tgt.qual == curr || tgt.qual.empty());
    }
    static bool match_any_paragraph( const para_t& para,
                                     const stmt_t::tgt_t& tgt )
    {
      assert( tgt.qual.empty() );
      return para.name == tgt.name;
    }
    static bool match( const para_t& para,
                       const stmt_t::tgt_t& tgt )
    {
      if( tgt.qual.empty() ) {
        return para.parent_name() == tgt.name
          ||   para.name == tgt.name;
      }
      return para.name == tgt.name
        &&   para.parent_name() == tgt.qual;
    }

    void dump(const stmt_t& stmt) {
      std::string target( stmt.tgts.first.name );
      if( ! stmt.tgts.first.qual.empty() ) {
        target += " of " + stmt.tgts.first.qual;
      }
      if( ! stmt.tgts.second.name.empty() ) {
        target += " THRU " + stmt.tgts.second.name;
      }
      if( ! stmt.tgts.second.qual.empty() ) {
        target += " of " + stmt.tgts.second.qual;
      }

      fprintf(stderr, "line %d in section #%lu: PERFORM %s\n",
              stmt.line, (unsigned long)stmt.curr, target.c_str());
      fprintf(stderr, "%lu Sections:\n", (unsigned long)sects.size());
      for( auto sect : sects ) {
        fprintf(stderr, "\t" "#%lu %s\n", (unsigned long)sect.isym, sect.name.c_str());
      }
      fprintf(stderr, "%lu Paragraphs:\n", (unsigned long)paras.size());
      for( auto para : paras ) {
        fprintf(stderr, "\t" "#%lu %s of #%lu\n",
                (unsigned long)para.isym, para.name.c_str(), (unsigned long)para.parent);
      }
      return;
    }
  }; // procedures


  static stmt_t prototype;
  static std::list<stmt_t> stmts;

  bool
  statements_verify() {
    size_t nerr = 0;
    size_t iprog = current_program_index();
    const char *program_name = cbl_label_of(symbol_at(iprog))->name;
    // instantiate procedure targets for current program from the symbol table
    procedures_t procedures(iprog);

    // Verify each PERFORM statement target is a unique reference
    for( const auto& stmt : stmts ) {
      gcc_assert(stmt.curr);
      if( symbol_at(stmt.curr)->program != iprog ) continue;
      stmt_t::found_t found = procedures.find(stmt, stmt.tgts.first.lcase());
      stmt_t::found_t thru  = procedures.find(stmt, stmt.tgts.second.lcase());

      if( found.n == 1 && (thru.n == 1 || stmt.tgts.second.empty()) ) {
        if( stmt.tgts.first.qual.empty() ) {
          dbgmsg("%s:%d PERFORM %s is ok", program_name, stmt.line,
                 stmt.tgts.first.name.c_str());
        } else {
          dbgmsg("%s:%d PERFORM %s of %s is ok", program_name, stmt.line,
                 stmt.tgts.first.name.c_str(),
                 stmt.tgts.first.qual.c_str());
        }
        continue;
      }
      nerr++;
      cbl_loc_t loc(stmt.line);
      if( found.n != 1 ) {
        stmt.error(loc, stmt.tgts.first, found);
        if( nerr == 1 && yydebug ) {
          procedures.dump(stmt);
        }
      }
      if( thru.n != 1 && ! stmt.tgts.second.empty() ) {
        stmt.error(loc, stmt.tgts.second, thru);
      }
    }
    return nerr == 0;
  }

  void statement_add() {
    stmts.push_back(prototype);
    prototype = stmt_t();
  }
  void
  statement_compose( int line, size_t isection, // isection is where the PERFORM is
                       const cbl_name_t para,
                       const cbl_name_t qual ) {
    std::string qual_name;
    if( qual ) qual_name = qual;
    if( prototype.tgts.first.name.empty() ) {
      prototype = stmt_t( line, isection, para, qual );
    } else {
      prototype.thru( para, qual );
    }
  }
} // end match_proc namespace

/*
 * Every reference occurs in a {program,section,paragraph} context,
 * even if they're implicit.
 */

typedef std::multimap<procdef_t, std::list<procref_t>> procedures_t;

static std::map<size_t, procedures_t> programs;
static procedures_t::iterator current_procedure = programs.end()->second.end();

/*
 * If a procedure reference uses only one name, it could refer to a
 * section or paragraph. The "paragraph" name in the reference, if not
 * paired with a section name, might refer to a section.
 *
 * For a 1-name reference:
 *   a global match means the name is defined exactly once
 *   a local  match matches a unique paragraph name in the
 *            section in which the reference occurs, or the section name itself
 *
 * No paragraph can have the same name as a section.
 */
class procedure_match {
  const procref_base_t& ref;
public:
  explicit procedure_match( const procref_base_t& ref ) : ref(ref) {}
  // Match a 2-name reference to section & paragraph, else to one or the other.
  bool operator()( procedures_t::const_reference elem ) {
    const procdef_t& key = elem.first;

    if( ref.has_section() ) return ref == key;

    bool hit =
      (!key.has_paragraph() && 0 == strcasecmp(key.section(), ref.paragraph()))
      ||                       0 == strcasecmp(key.paragraph(), ref.paragraph());
    return hit;
  }
};

static bool
globally_unique( size_t program, const procref_t& ref ) {
  const procedures_t& procedures = programs[program];
  assert(!procedures.empty());
  return 1 == count_if(procedures.begin(), procedures.end(), procedure_match(ref));
}

static bool
locally_unique( size_t program, const procdef_t& key, const procref_t& ref ) {
  const procedures_t& procedures = programs[program];
  assert(!procedures.empty());
  const char *section_name = ref.has_section()? ref.section() : key.section();
  procref_base_t full_ref(section_name, ref.paragraph());

  return 1 == procedures.count(procdef_t(full_ref));
}

// Add each section and paragraph to the map as it occurs in the Cobol text.
void
procedure_definition_add( size_t program, const cbl_label_t *procedure ) {
  const char *section_name = NULL, *paragraph_name = NULL;
  size_t isym = symbol_index(symbol_elem_of(procedure));

  if( procedure->type == LblParagraph ) {
    if( procedure->parent > 0) {
      section_name = cbl_label_of(symbol_at(procedure->parent))->name;
    }
    paragraph_name = procedure->name;

  } else {
    assert( procedure->type == LblSection );
    section_name = procedure->name;
  }

  procdef_t key( section_name, paragraph_name, isym );
  current_procedure =
    programs[program].insert( make_pair(key, procedures_t::mapped_type()) );
}

// Add each procedure reference as it occurs in the Cobol text, in context.
void
procedure_reference_add( const char *section, const char *paragraph,
                         int line, size_t context )
{
  current_procedure->second.push_back( procref_t(section, paragraph,
                                                 line, context) );
}

// Verify each reference in a map element is locally or globally unique
class is_unique {
  size_t program;
  procedures_t::key_type key;
public:
  is_unique( size_t program, const procedures_t::key_type& key )
    : program(program)
    , key(key)
  {}

  bool operator()( procedures_t::mapped_type::const_reference ref ) {
    return
      locally_unique( program, key, ref ) ||
      globally_unique( program, ref);
  }
};

#define DUMP_PROCEDURE_CALLS 0
#if DUMP_PROCEDURE_CALLS
static void procedure_calls_dump( size_t program ) {
  procedures_t& procedures = programs[program];
  for( const auto& proc : procedures ) {
    const procdef_t& def(proc.first);
    const auto& refs(proc.second);
    auto L = def.label_of();
    if( L ) {
      fprintf(stderr, "call to %s", L->name);
      if( L->parent ) {
        auto S = cbl_label_of(symbol_at(L->parent));
        fprintf(stderr, " of %s", S->name);
      }
      fprintf(stderr, ":\n");
      for( const procref_t& ref : refs ) {
        fprintf(stderr, "\t" "from %s ", ref.paragraph());
        if( ref.section()[0] ) fprintf(stderr, "of %s", ref.section());
        fprintf(stderr, "on line %d\n", ref.line_number());
      }
    }
  }
}
#endif

procref_t *
ambiguous_reference( size_t program ) {
  procedures_t& procedures = programs[program];

#if DUMP_PROCEDURE_CALLS
  procedure_calls_dump(program);
#endif
  for( const auto& proc : procedures ) {
    procedures_t::mapped_type::const_iterator
      ambiguous = find_if_not( proc.second.begin(), proc.second.end(),
                               is_unique(program, proc.first) );
    if( proc.second.end() != ambiguous ) {
      if( yydebug ) {
        dbgmsg("%s: %s of '%s' has " HOST_SIZE_T_PRINT_UNSIGNED " "
               "potential matches among references", __func__,
               ambiguous->paragraph(), ambiguous->section(),
               (fmt_size_t)procedures.count(procdef_t(*ambiguous)));
        for( const auto& ref : proc.second ) {
          fprintf(stderr, "\tline %d from {%s}: %s",
                  ref.line_number(), ref.called_from(), ref.paragraph());
          if( ref.section()[0] ) fprintf(stderr, "of %s", ref.section());
          fprintf(stderr, "\n");
        }
      }
      return new procref_t(*ambiguous);
    }
  }
  return NULL;
}

/*
 * See declaratives nonterminal in parse.y
 */
// Todo: unused
cbl_label_t *
intradeclarative_reference() {
  const procedures_t& procedures = programs[current_program_index()];

  for( auto elem : procedures ) {
    procdef_t key( elem.first );
    auto L = key.label_of();
    if( L->type != LblNone ) return L;
  }
  return NULL;
}

class next_group {
  size_t isym;
public:
 explicit next_group( const symbol_elem_t *group ) : isym(symbol_index(group)) {}

  // return true if elem is not a member of the group
  bool operator()( const symbol_elem_t& elem ) {
    if( elem.type != SymField ) return false;
    if( symbol_index(&elem) == isym ) return false;
    return cbl_field_of(&elem)->parent < isym;
  }
};

static void
parent_names( const symbol_elem_t *elem,
              const symbol_elem_t *group, std::list<const char *>& names ) {

  if( is_filler(cbl_field_of(elem)) ) return;

  for( const symbol_elem_t *e=elem; e && group < e; e = symbol_parent(e) ) {
    names.push_front( cbl_field_of(e)->name );
  }
}

class find_corresponding {
public:
  enum type_t { arith_op, move_op };
private:
  symbol_elem_t *lgroup, *rgroup;
  type_t type;
public:
  find_corresponding( symbol_elem_t *lgroup,
                      symbol_elem_t *rgroup, type_t type )
    : lgroup(lgroup), rgroup(rgroup), type(type)
  {
    dbgmsg( "%s:%d: for #" HOST_SIZE_T_PRINT_UNSIGNED
            " %s and #" HOST_SIZE_T_PRINT_UNSIGNED " %s on line %d",
            __func__, __LINE__,
            (fmt_size_t)symbol_index(lgroup), cbl_field_of(lgroup)->name,
            (fmt_size_t)symbol_index(rgroup), cbl_field_of(rgroup)->name, yylineno );
  }

  static bool
  any_redefines( const cbl_field_t& field, const symbol_elem_t *group ) {
    for( const cbl_field_t *f = &field; f && f->parent > 0; f = parent_of(f) ) {
      const symbol_elem_t *e = symbol_at(f->parent);
      if( e == group || e->type != SymField ) break;
      if( symbol_redefines(f) ) return true;
    }
    return false;
  }

  corresponding_fields_t::value_type
  operator()( const symbol_elem_t& that ) {
    if( &that == lgroup )                  return std::make_pair(0,0);
    if( that.type != SymField )            return std::make_pair(0,0);

    const cbl_field_t& lfield( *cbl_field_of(&that) );

    switch(lfield.level) {
    case 66: case 77: case 88:
      return std::make_pair(0,0);
    default:
      if( any_redefines(lfield, lgroup) ) return std::make_pair(0,0);
      if( is_filler(&lfield) )            return std::make_pair(0,0);
      if( is_table(&lfield) )             return std::make_pair(0,0);
      break;
    }

    std::list<const char *> names;
    parent_names( &that, lgroup, names );
    names.push_front(cbl_field_of(rgroup)->name);

    symbol_elem_t *e = symbol_find_of( that.program, names, symbol_index(rgroup) );
    if( !e ) return std::make_pair(0,0);

    const cbl_field_t& rfield( *cbl_field_of(e) );

    switch(rfield.level) {
    case 66: case 77: case 88:
      return std::make_pair(0,0);
    default:
      if( any_redefines(rfield, rgroup) ) return std::make_pair(0,0);
      if( is_table(&rfield) )             return std::make_pair(0,0);
      break;
    }

    switch(type) {
    case arith_op:
      if( !(is_numeric(lfield.type) && is_numeric(rfield.type)) ) {
        return std::make_pair(0,0);
      }
      break;
    case move_op:
      if( !(is_elementary(lfield.type) || is_elementary(rfield.type)) ) {
        return std::make_pair(0,0);
      }
      break;
    }

    return std::make_pair( symbol_index(&that), symbol_index(e));
  }
};

static corresponding_fields_t
corresponding_fields( cbl_field_t *lhs, cbl_field_t *rhs,
                      find_corresponding::type_t type ) {
  corresponding_fields_t output;
  assert(lhs); assert(rhs);
  assert(lhs->type == FldGroup && rhs->type == FldGroup);

  struct { symbol_elem_t *a, *z; } lhsg;

  lhsg.a = symbols_begin(field_index(lhs));
  lhsg.z = std::find_if( lhsg.a, symbols_end(), next_group(lhsg.a) );

  dbgmsg("%s:%d: examining " HOST_SIZE_T_PRINT_UNSIGNED " symbols after %s",
          __func__, __LINE__,
          (fmt_size_t)(lhsg.z - lhsg.a), lhs->name);

  find_corresponding finder( symbol_at(field_index(lhs)),
                             symbol_at(field_index(rhs)), type );
  std::transform( lhsg.a, lhsg.z, std::inserter(output, output.begin()), finder );

  output.erase(0);

  dbgmsg( "%s:%d: %s and %s have " HOST_SIZE_T_PRINT_UNSIGNED
          " corresponding fields",
          __func__, __LINE__, lhs->name, rhs->name, (fmt_size_t)output.size() );

  return output;
}

corresponding_fields_t
corresponding_move_fields( cbl_field_t *lhs, cbl_field_t *rhs ) {
  return corresponding_fields( lhs, rhs, find_corresponding::move_op );
}

corresponding_fields_t
corresponding_arith_fields( cbl_field_t *lhs, cbl_field_t *rhs ) {
  return corresponding_fields( lhs, rhs, find_corresponding::arith_op );
}

char
date_time_fmt( const char input[] ) {
  if( ! input ) return 0;

#define DATE_FMT_B  "(YYYYMMDD|YYYYDDD|YYYYWwwD)"
#define DATE_FMT_E  "(YYYY-MM-DD|YYYY-DDD|YYYY-Www-D)"
#define TIME_FMT1   "hhmmss([.,]s+)?"
#define TIME_FMT3   "hhmmss([.,]s+)?Z"
#define TIME_FMT5   "hhmmss([.,]s+)?[+]hhmm"
#define TIME_FMT2   "hh:mm:ss([.,]s+)?"
#define TIME_FMT4   "hh:mm:ss([.,]s+)?Z"
#define TIME_FMT6   "hh:mm:ss([.,]s+)?[+]hh:mm"

#define TIME_FMT_B  "(" TIME_FMT1 "|" TIME_FMT3 "|"  TIME_FMT5 ")"
#define TIME_FMT_E  "(" TIME_FMT2 "|" TIME_FMT4 "|"  TIME_FMT6 ")"

  static bool compiled = false;
  static struct fmts_t {
    regex_t reg; char type; char pattern[256];
  } fmts[] = {
    { regex_t(), 'D', "^((" DATE_FMT_B "T" TIME_FMT_B ")|("
                            DATE_FMT_E "T" TIME_FMT_E "))$" },
    { regex_t(), 'd', "^(" DATE_FMT_B "|" DATE_FMT_E ")$" },
    { regex_t(), 't', "^(" TIME_FMT_B "|" TIME_FMT_E ")$" },
  };
  int cflags = REG_EXTENDED | REG_ICASE, eflags=0;
  regmatch_t m[5];
  char result = 0;

  if( ! compiled ) {
    for( auto& fmt : fmts ) {
      int erc;
      if( (erc = regcomp(&fmt.reg, fmt.pattern, cflags)) != 0 ) {
        char msg[80];
        regerror(erc, &fmt.reg, msg, sizeof(msg));
        cbl_errx( "%s: regcomp: %s", __func__, msg );
      }
    }
    compiled = true;
  }

  for( auto& fmt : fmts ) {
    if( 0 == regexec(&fmt.reg, input, COUNT_OF(m), m, eflags) ) {
      result = fmt.type;
      break;
    }
  }

  return result;
}



/*
 * Development support
 */

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wunused-variable"

struct input_file_t {
  ino_t inode;
  int lineno;
  const char *name;

  input_file_t( const char *name, ino_t inode,
                int lineno=1 )
    : inode(inode), lineno(lineno), name(name)
  {
    if( inode == 0 ) inode_set();
  }
  bool operator==( const input_file_t& that ) const {
    return inode == that.inode;
  }
 protected:
  void inode_set()  {
    struct stat sb;
    if( -1 == stat(name, &sb) ) {
      cbl_err( "could not stat '%s'", name);
    }
    inode = sb.st_ino;
  }
};

class unique_stack : public std::stack<input_file_t>
{
  friend void cobol_set_pp_option(int opt);
  bool option_m;
  std::set<std::string> all_names;

  const char *
  no_wd( const char *wd, const char *name ) {
    int i;
    for( i=0; wd[i] == name[i]; i++ ) i++;
    if( wd[i] == '\0' && name[i] == '/' ) i++;
    return yydebug? name : name + i;
  }

 public:
  unique_stack() : option_m(false) {}

  bool push( const value_type& value ) {
    auto ok = std::none_of( c.cbegin(), c.cend(),
                            [value]( const auto& that ) {
                              return value == that;
                                } );
    if( ok ) {
      std::stack<input_file_t>::push(value);
      all_names.insert(value.name);
      return true;
    }
    size_t n = c.size();
    if( n > 1 ) {
      char *wd = get_current_dir_name();
      if( wd ) {
        dbgmsg( "depth line copybook filename\n"
                "----- ---- --------"
                "----------------------------------------");
        for( const auto& v : c ) {
          dbgmsg( " %4" GCC_PRISZ "u %4d %s",
                  (fmt_size_t)(c.size() - --n), v.lineno, no_wd(wd, v.name) );
        }
      } else {
        dbgmsg("unable to get current working directory: %s", xstrerror(errno));
      }
      free(wd);
    }
    return false;
  }

  // Look down into the stack. peek(0) == top()
  const input_file_t& peek( size_t n ) const {
    gcc_assert( n < size() );
    return c.at(size() - ++n);
  }

  void option( int opt ) { // capture other preprocessor options eventually
    assert(opt == 'M');
    option_m = true;
  }
  int option() const {
    return option_m?  'M' : 0;
  }

  void print() const {
    std::string input( top().name );
    printf( "%s: ", input.c_str() );
    for( const auto& name : all_names ) {
      if( name != input )
	printf( "\\\n\t%s ", name.c_str() );
    }
    printf("\n");
  }
};

static const char *input_filename_vestige;
static unique_stack input_filenames;
static std::map<std::string, ino_t> old_filenames;
static const unsigned int sysp = 0;  // not a C header file, cf. line-map.h

void cobol_set_pp_option(int opt) {
  // capture other preprocessor options eventually
  assert(opt == 'M');
  input_filenames.option_m = true;
}

static bool trunc_binary;

bool cobol_trunc_binary() {
  return trunc_binary;
}
void cobol_trunc_binary( int cobol_trunc_binary ) {
  trunc_binary = cobol_trunc_binary != 0;
}

/*
 * Maintain a stack of input filenames.  Ensure the files are unique (by
 * inode), to prevent copybook cycles. Before pushing a new name, Record the
 * line number that was is current for the current name, so that it can be
 * restored when the usurper is popped.
 *
 * Both the file-reader (lexio) and the scanner use this stack.  Lexio uses it
 * to enforce uniqueness, and the scanner to maintain line numbers.
 */
bool cobol_filename( const char *name, ino_t inode ) {
  if( inode == 0 ) {
    auto p = old_filenames.find(name);
    if( p == old_filenames.end() ) {
      for( auto& elem : old_filenames ) {
        dbgmsg("%6" GCC_PRISZ "u %-30s",
               (fmt_size_t)elem.second, elem.first.c_str());
      }
      cbl_errx( "logic error: missing inode for %s", name);
    }
    else {
      inode = p->second;
      assert(inode != 0);
    }
  }

  linemap_add(line_table, LC_ENTER, sysp, name, 1);
  input_filename_vestige = name;
  bool pushed = input_filenames.push( input_file_t(name, inode, 1) );
  dbgmsg("%s: %s %s line %d-%d inode %lu", __func__,
         pushed? "pushed" : "set to", name,
         cobol_location().first_line,
         cobol_location().last_line, (unsigned long) inode);
  return pushed;
}

const char *
cobol_lineno( int lineno ) {
  if( input_filenames.empty() ) return NULL;
  auto& input( input_filenames.top() );
  input.lineno = lineno;
  dbgmsg("%s:%d: saved %s, line %d", __func__, __LINE__,
         input.name, input.lineno);
  return input.name;
}

/*
 * This function is called from the scanner, usually when a copybook is on top
 * of the input stack, before the parser retrieves the token and resets the
 * current filename.  For that reason, we normally want to line number of the
 * file that is about to become the current one, which is the one behind top().
 *
 * If somehow we arrive here when there is nothing underneath, we return the
 * current line number, or zero if there's no input.  The only consequence is
 * that the reported line number might be wrong.
 */
int
cobol_lineno() {
  if( input_filenames.empty() ) return 0;
  size_t n = input_filenames.size() < 2? 0 : 1;
  const auto& input( input_filenames.peek(n) );
  dbgmsg("%s:%d: fetch %s, line %d", __func__, __LINE__,
         input.name, input.lineno);
  return input.lineno;
}

const char *
cobol_filename() {
  return input_filenames.empty()?
    input_filename_vestige : input_filenames.top().name;
}

void
cobol_filename_restore() {
  assert(!input_filenames.empty());
  const input_file_t& top( input_filenames.top() );
  old_filenames[top.name] = top.inode;
  input_filename_vestige = top.name;

  dbgmsg("%s: LEAVE %s", __func__, top.name);

  input_filenames.pop();

  linemap_add(line_table, LC_LEAVE, sysp, NULL, 0);
}

uint64_t
symbol_unique_index( const struct symbol_elem_t *e ) {
  assert(e);
  uint64_t usym = symbol_index(e);
  if( ! input_filenames.empty() ) {
    uint64_t inode = input_filenames.top().inode;
    static const int half_bits = sizeof(uint64_t)*4;
    usym ^= inode>>half_bits;
    usym ^= inode<<half_bits;
  }
  return usym;
}

static int first_line_minus_1 = 0;
static location_t token_location_minus_1 = 0;
static location_t token_location = 0;

location_t current_token_location() { return token_location; }
location_t current_token_location(const location_t& loc) {
  return token_location = loc;
}
location_t current_location_minus_one() { return token_location_minus_1; }
void current_location_minus_one_clear()
  {
  first_line_minus_1 = 0;
  }

/*
 * Update global token_location with a location_t expressing a source range
 * with start and caret at the first line/column of LOC, and finishing at the
 * last line/column of LOC.
 */
void
gcc_location_set( const cbl_loc_t& loc ) {
  // Set the position to the first line & column in the location.
  static location_t loc_m_1 = 0;
  const location_t
    start_line   = linemap_line_start( line_table, loc.first_line, 80 ),
    token_start  = linemap_position_for_column( line_table, loc.first_column),
    finish_line  = linemap_line_start( line_table, loc.last_line, 80 ),
    token_finish = linemap_position_for_column( line_table, loc.last_column);
  token_location = make_location (token_start, token_start, token_finish);

  if( loc.first_line > first_line_minus_1 ) {
    // In order for GDB-COBOL to be able to step through COBOL code properly,
    // it is sometimes necessary for the code at the beginning of a COBOL
    // line to be using the location_t of the previous line.  This is true, for
    // example, when laying down the infrastructure code between the last
    // statement of a paragraph and the code created at the beginning of the
    // following paragragh.  This code assumes that token_location values of
    // interest are monotonic, and stores that prior value.
    first_line_minus_1 = loc.first_line;
    token_location_minus_1 = loc_m_1;
    loc_m_1 = token_location;
  }

  location_dump(__func__, __LINE__, "parser", loc);
}

#ifdef NDEBUG
# define verify_format(M)
#else
#include <regex.h>

static void
verify_format( const char gmsgid[] ) {
  static const char pattern[] = "%[[:digit:]][[:digit:].]*[^s]";
  static regex_t re;
  static int cflags = REG_EXTENDED;
  static int status = regcomp( &re, pattern, cflags );

  if( status != 0 ) {
    static char errbuf[80];
    int n = regerror(status, &re, errbuf, sizeof(errbuf));
    gcc_assert(size_t(n) < sizeof(errbuf));
    fprintf(stderr, "%s:%d: %s", __func__, __LINE__, errbuf);
    return;
  }
  gcc_assert(status == 0);

  regmatch_t rm[30];

  if( REG_NOMATCH != regexec(&re, gmsgid, COUNT_OF(rm), rm, 0) ){
    fprintf(stderr, "bad diagnositic format: '%s'\n", gmsgid);
  }
}
#endif

static const diagnostics::option_id option_zero;

void gcc_location_dump() {
    linemap_dump_location( line_table, token_location, stderr );
    fprintf(stderr, "\n");
}

// tree.h defines yy_flex_debug as a macro because options.h
#ifdef yy_flex_debug
#undef yy_flex_debug
#endif
void
location_dump( const char func[], int line, const char tag[],
               const cbl_loc_t& loc, bool force) {
  extern int yy_flex_debug; // cppcheck-suppress shadowVariable
  if( yy_flex_debug ) {
    const char *detail = gcobol_getenv("update_location");
    if( force || detail ) { // cppcheck-suppress knownConditionTrueFalse
      bool gcc_detail = force || (detail && detail[0] == '2');
      fprintf(stderr, "%s:%d: %s location (%d,%d) to (%d,%d)\n",
              func, line, tag,
              loc.first_line, loc.first_column, loc.last_line, loc.last_column);
      if( gcc_detail ) gcc_location_dump();
    }
  }
}

void ydferror( const char gmsgid[], ... ) ATTRIBUTE_GCOBOL_DIAG(1, 2);

void
ydferror( const char gmsgid[], ... ) {
  verify_format(gmsgid);
  parse_error_inc();
  auto_diagnostic_group d;
  va_list ap;
  va_start (ap, gmsgid);
  rich_location richloc (line_table, token_location);
  /*bool ret =*/ global_dc->diagnostic_impl (&richloc, nullptr, option_zero,
                                             gmsgid, &ap,
                                             diagnostics::kind::error);
  va_end (ap);
}

extern int yychar;
extern cbl_loc_t yylloc;

/*
 * temp_loc_t is a hack in lieu of "%define parse.error custom".  When
 * instantiated, if there is a lookahead token (or one is provided), it sets
 * the global token_location, which is passed to the diagnostic framework. The
 * original value is restored when the instantiated variable goes out of scope.
 */
class temp_loc_t {
  location_t orig;
 public:
  temp_loc_t() : orig(token_location) {
    if( yychar < 3 ) return;

    gcc_location_set(yylloc); // use lookahead location
  }
  explicit temp_loc_t( const cbl_loc_t& loc) : orig(token_location) {
    gcc_location_set(loc);
  }
  ~temp_loc_t() {
    if( orig != token_location ) {
      token_location = orig;
    }
  }
};

void error_msg( const cbl_loc_t& loc, const char gmsgid[], ... ) {
  temp_loc_t looker(loc);
  verify_format(gmsgid);
  parse_error_inc();
  global_dc->begin_group();
  va_list ap;
  va_start (ap, gmsgid);
  rich_location richloc (line_table, token_location);
  bool ret = global_dc->diagnostic_impl (&richloc, nullptr, option_zero,
                                         gmsgid, &ap,
                                         diagnostics::kind::error);
  va_end (ap);
  global_dc->end_group();
}

bool
warn_msg( const cbl_loc_t& loc, const char gmsgid[], ... )
  ATTRIBUTE_GCOBOL_DIAG(2, 3);

bool
warn_msg( const cbl_loc_t& loc, const char gmsgid[], ... ) {
  temp_loc_t looker(loc);
  verify_format(gmsgid);
  auto_diagnostic_group d;
  va_list ap;
  va_start (ap, gmsgid);
  rich_location richloc (line_table, token_location);
  auto ret = emit_diagnostic_valist( diagnostics::kind::warning,
                                     token_location,
                                     option_zero, gmsgid, &ap );
  va_end (ap);
  return ret;
}

void error_msg_direct( const char gmsgid[], ... ) {
  verify_format(gmsgid);
  parse_error_inc();
  auto_diagnostic_group d;
  va_list ap;
  va_start (ap, gmsgid);
  /*auto ret = */emit_diagnostic_valist( diagnostics::kind::error,
                                         token_location,
                                         option_zero, gmsgid, &ap );
  va_end (ap);
}

void
yyerror( const char gmsgid[], ... ) {
  temp_loc_t looker;
  verify_format(gmsgid);
  parse_error_inc();
  global_dc->begin_group();
  va_list ap;
  va_start (ap, gmsgid);
  rich_location richloc (line_table, token_location);
  /*bool ret =*/ global_dc->diagnostic_impl ( &richloc,
                                              nullptr,
                                              option_zero,
                                              gmsgid,
                                              &ap, diagnostics::kind::error);
  va_end (ap);
  global_dc->end_group();
}

/*
 * Sometimes during parsing an error is noticed late. This message refers back
 * to an arbitrary file and line number.
 */
void
yyerrorvl( int line, const char *filename, const char fmt[], ... ) {
  verify_format(fmt);
  parse_error_inc();
  auto_diagnostic_group d; // not needed unless we can use global_dc
  char *msg;
  va_list ap;

  va_start(ap, fmt);
  msg = xvasprintf(fmt, ap);

  if( !filename ) filename = cobol_filename();

  fprintf( stderr, "%s:%d: %s\n", filename, line, msg);

  free(msg);
  va_end(ap);
}

static inline size_t
matched_length( const regmatch_t& rm ) { return rm.rm_eo - rm.rm_so; }

int
cobol_fileline_set( const char line[] ) {
  static const char pattern[] = "#line +([[:alnum:]]+) +[\"']([^\"']+). *\n";
  static const int cflags = REG_EXTENDED | REG_ICASE;
  static regex_t re, *preg = NULL;

  int erc;
  regmatch_t pmatch[4];

  if( !preg ) {
    if( (erc = regcomp(&re, pattern, cflags)) != 0 ) {
        regerror(erc, &re, regexmsg, sizeof(regexmsg));
        dbgmsg( "%s:%d: could not compile regex: %s", __func__, __LINE__, regexmsg );
        return 0;
    }
    preg = &re;
  }
  if( (erc = regexec(preg, line, COUNT_OF(pmatch), pmatch, 0)) != 0 ) {
    if( erc != REG_NOMATCH ) {
      regerror(erc, preg, regexmsg, sizeof(regexmsg));
      dbgmsg( "%s:%d: could not compile regex: %s", __func__, __LINE__, regexmsg );
      return 0;
    }
    error_msg(yylloc, "invalid %<#line%> directive: %s", line );
    return 0;
  }

  const char
    *line_str = xstrndup(line + pmatch[1].rm_so, matched_length(pmatch[1])),
    *filename = xstrndup(line + pmatch[2].rm_so, matched_length(pmatch[2]));
  int fileline;

  if( 1 != sscanf(line_str, "%d", &fileline) ) {
    cbl_message(LexLineE,
                "could not parse line number %s from %<#line%> directive",
                line_str);
  }
  input_file_t input_file( filename, ino_t(0), fileline ); // constructor sets inode

  if( input_filenames.empty() ) {
    input_filenames.push(input_file);
  }

  input_file_t& file = input_filenames.top();
  file = input_file;

  return file.lineno;
}

//#define TIMING_PARSE
#ifdef TIMING_PARSE
class cbl_timespec {
  uint64_t now; // Nanoseconds
 public:
  cbl_timespec() {
    now = get_time_nanoseconds();
  }
  double ns() const {
    return now;
  }
  friend double operator-( const cbl_timespec& now, const cbl_timespec& then );
};

double
operator-( const cbl_timespec& now, const cbl_timespec& then ) {
  return (now.ns() - then.ns()) / 1000000000;
}
#endif

void parse_error_reset();

static int
parse_file( const char filename[] )
{
  if( (yyin = cdftext::lex_open(filename)) == NULL) {
    cbl_err("cannot open %s", filename);
  }

  parser_enter_file(filename);

  if( input_filenames.option() == 'M' ) {
    input_filenames.print();
    lexer_input_close(yyin);
    return 0;
  }

#ifdef TIMING_PARSE
  cbl_timespec start;
#endif

  int erc = yyparse();

#ifdef TIMING_PARSE
  cbl_timespec finish;
  double dt  = finish - start;
  printf("Overall parse & generate time is %.6f seconds\n", dt);
#endif

  parser_leave_file();

  lexer_input_close(yyin);

  if( erc ) {
    error_at (UNKNOWN_LOCATION, "failed compiling %s", filename);
  }

  return erc;
}

#pragma GCC diagnostic pop

extern int yy_flex_debug, yydebug;
extern int f_trace_debug;

void cobol_set_indicator_column( int column );
void ydfdebug( bool yn );

void
cobol_set_debugging( bool flex, bool yacc, bool parser )
{
  yy_flex_debug = flex? 1 : 0;
  yydebug = yacc? 1 : 0;
  ydfdebug( yacc );
  f_trace_debug = parser? 1 : 0;
}

os_locale_t os_locale = { "UTF-8", "C.UTF-8" };

void
cobol_parse_files (int nfile, const char **files)
{
  const char * opaque = setlocale(LC_CTYPE, "");
  if( ! opaque ) {
    cbl_message(ParLocaleW, "setlocale: unable to initialize LOCALE");
  } else {
    char *codeset = nl_langinfo(CODESET);
    if( ! codeset ) {
      cbl_message(ParLangInfoW, "%<nl_langinfo%> failed after %<setlocale()%> succeeded");
    } else {
      os_locale.codeset = codeset;
    }
  }
  assert(os_locale.codeset);

  for (int i = 0; i < nfile; i++) {
    parse_file (files[i]);
  }
}

/*  Uses the GCC internal_error () to output the formatted string.  Processing
    ends with a stack trace  */

void
cbl_internal_error(const char *gmsgid, ...) {
  verify_format(gmsgid);
  auto_diagnostic_group d;
  va_list ap;
  va_start(ap, gmsgid);
  emit_diagnostic_valist( diagnostics::kind::ice,
			  token_location, option_zero, gmsgid, &ap );
  va_end(ap);
  abort();  // This unnecessary statement is needed so that [[noreturn]]
  //        // doesn't cause a warning.
}

diagnostics::kind cbl_diagnostic_kind( cbl_diag_id_t id );
const char *    cbl_diagnostic_option( cbl_diag_id_t id );

void
cbl_unimplementedw(cbl_diag_id_t id, const char *gmsgid, ...) {
  verify_format(gmsgid);
  auto_diagnostic_group d;
  const char *option;
  char *msg = nullptr;

  diagnostics::kind kind = cbl_diagnostic_kind(id);
  if( kind == diagnostics::kind::ignored ) return;

  if( (option = cbl_diagnostic_option(id)) != nullptr ) {
    msg = xasprintf("%s [%s]", gmsgid, option);
    gmsgid = msg;
  }

  va_list ap;

  va_start(ap, gmsgid);
  emit_diagnostic_valist( kind, token_location, option_zero, gmsgid, &ap );
  va_end(ap);
  free(msg);
}

void
cbl_unimplemented(const char *gmsgid, ...) {
  verify_format(gmsgid);
  auto_diagnostic_group d;
  va_list ap;
  va_start(ap, gmsgid);
  emit_diagnostic_valist( diagnostics::kind::sorry,
			  token_location, option_zero, gmsgid, &ap );
  va_end(ap);
}

void
cbl_unimplemented_at( const cbl_loc_t& loc, const char *gmsgid, ... ) {
  temp_loc_t looker(loc);
  verify_format(gmsgid);
  auto_diagnostic_group d;
  va_list ap;
  va_start(ap, gmsgid);
  emit_diagnostic_valist( diagnostics::kind::sorry,
			  token_location, option_zero, gmsgid, &ap );
  va_end(ap);
}

/*
 * analogs to err(3) and errx(3).
 */

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wformat"
void
cbl_err(const char *fmt, ...) {
  auto_diagnostic_group d;
  char *gmsgid = xasprintf("%m: %s", fmt);
  verify_format(gmsgid);
  va_list ap;
  va_start(ap, fmt);
  emit_diagnostic_valist( diagnostics::kind::fatal,
			  token_location, option_zero, gmsgid, &ap );
  va_end(ap);
}
#pragma GCC diagnostic pop

void
cbl_errx(const char *gmsgid, ...) {
  verify_format(gmsgid);
  auto_diagnostic_group d;
  va_list ap;
  va_start(ap, gmsgid);
  emit_diagnostic_valist( diagnostics::kind::fatal,
			  token_location, option_zero, gmsgid, &ap );
  va_end(ap);
  }

/*
 * For a function that uses host *printf, %zu or %td or %wu are not ok, sadly.
 * not all supported host arches support those.  So, for *printf family one
 * needs to use macros like HOST_WIDE_INT_PRINT_DEC (for HOST_WIDE_INT
 * argument), or HOST_SIZE_T_PRINT_UNSIGNED (for size_t, with casts to
 * (fmt_size_t)).
 */
void
dbgmsg(const char *msg, ...) {
  if( yy_flex_debug || yydebug ) {
    fflush(stdout);
    va_list ap;
    va_start(ap, msg);
    vfprintf(stderr, msg, ap);
     fprintf(stderr, "\n");
    va_end(ap);
  }
}

bool fisdigit(int c)
  {
  return ISDIGIT(c);
  }
bool fisspace(int c)
  {
  return ISSPACE(c);
  }
int  ftolower(int c)
  {
  return TOLOWER(c);
  }
int  ftoupper(int c)
  {
  return TOUPPER(c);
  }
bool fisprint(int c)
  {
  return ISPRINT(c);
  }

// 8.9 Reserved words
static const std::set<std::string> reserved_words = {
  // GCC COBOL keywords
  "COMMAND-LINE",
  "COMMAND-LINE-COUNT",

  // GCC device names
  "C01",
  "C02",
  "C03",
  "C04",
  "C05",
  "C06",
  "C07",
  "C08",
  "C09",
  "C10",
  "C11",
  "C12",
  "CONSOLE",
  "S01",
  "S02",
  "S03",
  "S04",
  "S05",
  "STDERR",
  "STDIN",
  "STDOUT",
  "SYSIN",
  "SYSIPT",
  "SYSLIST",
  "SYSLST",
  "SYSOUT",
  "SYSPCH",
  "SYSPUNCH",
  "UPSI",

  // IBM keywords that GCC recognizes
  "BASIS",
  "CBL",
  "ENTER",
  "READY",
  "TITLE",
  "TRACE",
  "ALTER",
  "COBOL",
  "DATE-COMPILED",
  "DATE-WRITTEN",
  "DBCS",
  "DEBUGGING",
  "EGCS",
  "ENTRY",
  "EVERY",
  "INSTALLATION",
  "I-O-CONTROL",
  "KANJI",
  "LABEL",
  "NULLS",
  "PADDING",
  "PROCEDURES",
  "PROCEED",
  "RECORDING",
  "RERUN",
  "REVERSED",
  "SECURITY",
  "TALLY",
  "VOLATILE",
  "XML",
  "END-START",

  // ISO 2023 keywords
  "B_AND",
  "B_NOT",
  "B_OR",
  "B_SHIFT_L",
  "B_SHIFT_LC",
  "B_SHIFT_R",
  "B_SHIFT_RC",
  "B_XOR",
  "ACCEPT",
  "ACCESS",
  "ACTIVE-CLASS",
  "ADD",
  "ADDRESS",
  "ADVANCING",
  "AFTER",
  "ALIGNED",
  "ALL",
  "ALLOCATE",
  "ALPHABET",
  "ALPHABETIC",
  "ALPHABETIC-LOWER",
  "ALPHABETIC-UPPER",
  "ALPHANUMERIC",
  "ALPHANUMERIC-EDITED",
  "ALSO",
  "ALTERNATE",
  "AND",
  "ANY",
  "ANYCASE",
  "ARE",
  "AREA",
  "AREAS",
  "AS",
  "ASCENDING",
  "ASSIGN",
  "AT",
  "B-AND",
  "B-NOT",
  "B-OR",
  "B-SHIFT-L",
  "B-SHIFT-LC",
  "B-SHIFT-R",
  "B-SHIFT-RC",
  "B-XOR",
  "BASED",
  "BEFORE",
  "BINARY",
  "BINARY-CHAR",
  "BINARY-DOUBLE",
  "BINARY-LONG",
  "BINARY-SHORT",
  "BIT",
  "BLANK",
  "BLOCK",
  "BOOLEAN",
  "BOTTOM",
  "BY",
  "CALL",
  "CANCEL",
  "CF",
  "CH",
  "CHARACTER",
  "CHARACTERS",
  "CLASS",
  "CLASS-ID",
  "CLOSE",
  "CODE",
  "CODE-SET",
  "COL",
  "COLLATING",
  "COLS",
  "COLUMN",
  "COLUMNS",
  "COMMA",
  "COMMIT",
  "COMMON",
  "COMP",
  "COMPUTATIONAL",
  "COMPUTE",
  "CONDITION",
  "CONFIGURATION",
  "CONSTANT",
  "CONTAINS",
  "CONTENT",
  "CONTINUE",
  "CONTROL",
  "CONTROLS",
  "CONVERTING",
  "COPY",
  "CORR",
  "CORRESPONDING",
  "COUNT",
  "CRT",
  "CURRENCY",
  "CURSOR",
  "DATA",
  "DATA-POINTER",
  "DATE",
  "DAY",
  "DAY-OF-WEEK",
  "DE",
  "DECIMAL-POINT",
  "DECLARATIVES",
  "DEFAULT",
  "DELETE",
  "DELIMITED",
  "DELIMITER",
  "DEPENDING",
  "DESCENDING",
  "DESTINATION",
  "DETAIL",
  "DISPLAY",
  "DIVIDE",
  "DIVISION",
  "DOWN",
  "DUPLICATES",
  "DYNAMIC",
  "EC",
  "EDITING",
  "ELSE",
  "EMD-START",
  "END",
  "END-ACCEPT",
  "END-ADD",
  "END-CALL",
  "END-COMPUTE",
  "END-DELETE",
  "END-DISPLAY",
  "END-DIVIDE",
  "END-EVALUATE",
  "END-IF",
  "END-MULTIPLY",
  "END-OF-PAGE",
  "END-PERFORM",
  "END-READ",
  "END-RECEIVE",
  "END-RETURN",
  "END-REWRITE",
  "END-SEARCH",
  "END-SEND",
  "END-STRING",
  "END-SUBTRACT",
  "END-UNSTRING",
  "END-WRITE",
  "END-XML",
  "ENVIRONMENT",
  "EO",
  "EOP",
  "EQUAL",
  "ERROR",
  "EVALUATE",
  "EXCEPTION",
  "EXCEPTION-OBJECT",
  "EXCLUSIVE-OR",
  "EXIT",
  "EXTEND",
  "EXTERNAL",
  "FACTORY",
  "FALSE",
  "FARTHEST-FROM-ZERO",
  "FD",
  "FILE",
  "FILE-CONTROL",
  "FILLER",
  "FINAL",
  "FINALLY",
  "FIRST",
  "FLOAT-BINARY-128",
  "FLOAT-BINARY-32",
  "FLOAT-BINARY-64",
  "FLOAT-DECIMAL-16",
  "FLOAT-DECIMAL-34",
  "FLOAT-EXTENDED",
  "FLOAT-INFINITY",
  "FLOAT-LONG",
  "FLOAT-NOT-A-NUMBER-",
  "FLOAT-SHORT",
  "FOOTING",
  "FOR",
  "FORMAT",
  "FREE",
  "FROM",
  "FUNCTION",
  "FUNCTION-ID",
  "FUNCTION-POINTER",
  "GENERATE",
  "GET",
  "GIVING",
  "GLOBAL",
  "GO",
  "GOBACK",
  "GREATER",
  "GROUP",
  "GROUP-USAGE",
  "HEADING",
  "HIGH-VALUE",
  "HIGH-VALUES",
  "I-O",
  "I-OICONTROL",
  "IDENTIFICATION",
  "IF",
  "IN",
  "IN-ARITHMETIC-RANGE",
  "INDEX",
  "INDEXED",
  "INDICATE",
  "INHERITS",
  "INITIAL",
  "INITIALIZE",
  "INITIATE",
  "INPUT",
  "INPUT-OUTPUT",
  "INSPECT",
  "INTERFACE",
  "INTERFACE-ID",
  "INTO",
  "INVALID",
  "INVOKE",
  "IS",
  "JUST",
  "JUSTIFIED",
  "KEY",
  "LAST",
  "LEADING",
  "LEFT",
  "LENGTH",
  "LESS",
  "LIMIT",
  "LIMITS",
  "LINAGE",
  "LINAGE-COUNTER",
  "LINE",
  "LINE-COUNTER",
  "LINES",
  "LINKAGE",
  "LOCAL-STORAGE",
  "LOCALE",
  "LOCATION",
  "LOCK",
  "LOW-VALUE",
  "LOW-VALUES",
  "MERGE",
  "MESSAGE-TAG",
  "METHOD-ID",
  "MINUS",
  "MODE",
  "MOVE",
  "MULTIPLY",
  "NATIONAL",
  "NATIONAL-EDITED",
  "NATIVE",
  "NEAREST-TO-ZERO",
  "NEGATIVE",
  "NESTED",
  "NEXT",
  "NO",
  "NOT",
  "NULL",
  "NUMBER",
  "NUMERIC",
  "NUMERIC-EDITED",
  "OBJECT",
  "OBJECT-COMPUTER",
  "OBJECT-REFERENCE",
  "OCCURS",
  "OF",
  "OFF",
  "OMITTED",
  "ON",
  "OPEN",
  "OPTIONAL",
  "OPTIONS",
  "OR",
  "ORDER",
  "ORGANIZATION",
  "OTHER",
  "OUTPUT",
  "OVERFLOW",
  "OVERRIDE",
  "PACKED-DECIMAL",
  "PAGE",
  "PAGE-COUNTER",
  "PERFORM",
  "PF",
  "PH",
  "PIC",
  "PICTURE",
  "PLUS",
  "POINTER",
  "POSITIVE",
  "PRESENT",
  "PRINTING",
  "PROCEDURE",
  "PROGRAM",
  "PROGRAM-ID",
  "PROGRAM-POINTER",
  "PROPERTY",
  "PROTOTYPE",
  "QUIET",
  "QUOTE",
  "QUOTES",
  "RAISE",
  "RAISING",
  "RANDOM",
  "RD",
  "READ",
  "RECEIVE",
  "RECORD",
  "RECORDS",
  "REDEFINES",
  "REEL",
  "REFERENCE",
  "RELATIVE",
  "RELEASE",
  "REMAINDER",
  "REMOVAL",
  "RENAMES",
  "REPLACE",
  "REPLACING",
  "REPORT",
  "REPORTING",
  "REPORTS",
  "REPOSITORY",
  "RESERVE",
  "RESET",
  "RESUME",
  "RETRY",
  "RETURN",
  "RETURNING",
  "REWIND",
  "REWRITE",
  "RF",
  "RH",
  "RIGHT",
  "ROLLBACK",
  "ROUNDED",
  "RUN",
  "SAME",
  "SCREEN",
  "SD",
  "SEARCH",
  "SECTION",
  "SELECT",
  "SELF",
  "SEND",
  "SENTENCE",
  "SEPARATE",
  "SEQUENCE",
  "SEQUENTIAL",
  "SET",
  "SHARING",
  "SIGN",
  "SIGNALING",
  "SIZE",
  "SORT",
  "SORT-MERGE",
  "SOURCE",
  "SOURCE-COMPUTER",
  "SOURCES",
  "SPACE",
  "SPACES",
  "SPECIAL-NAMES",
  "STANDARD",
  "STANDARD-1",
  "STANDARD-2",
  "START",
  "STATUS",
  "STOP",
  "STRING",
  "SUBTRACT",
  "SUM",
  "SUPER",
  "SUPPRESS",
  "SYMBOLIC",
  "SYNC",
  "SYNCHRONIZED",
  "SYSTEM-DEFAULT",
  "TABLE",
  "TALLYING",
  "TERMINATE",
  "TEST",
  "THAN",
  "THEN",
  "THROUGH",
  "THRU",
  "TIME",
  "TIMES",
  "TO",
  "TOP",
  "TRAILING",
  "TRUE",
  "TYPE",
  "TYPEDEF",
  "UNIT",
  "UNIVERSAL",
  "UNLOCK",
  "UNSTRING",
  "UNTIL",
  "UP",
  "UPON",
  "USAGE",
  "USE",
  "USER-DEFAULT",
  "USING",
  "VAL-STATUS",
  "VALID",
  "VALIDATE",
  "VALIDATE-STATUS",
  "VALUE",
  "VALUES",
  "VARYING",
  "WHEN",
  "WITH",
  "WORKING-STORAGE",
  "WRITE",
  "XOR",
  "ZERO",
  "ZEROES",
  "ZEROS",
  "+",
  "-",
  "*",
  "/",
  "**",
  "<",
  "<=",
  "<>",
  "=",
  ">",
  ">=",
  "&",
  "*>",
  "::",
  ">>",
};

// 8.10 Context-sensitive words
static const std::set<std::string> context_sensitive_words = {
  "ACTIVATING",              // MODULE-NAME intrinsic function
  "ANUM",                    // CONVERT intrinsic function
  "APPLY",                   // I-O-CONTROL paragraph
  "ARITHMETIC",              // OPTIONS paragraph
  "ATTRIBUTE",               // SET statement
  "AUTO",                    // screen description entry
  "AUTOMATIC",               // LOCK MODE clause
  "AWAY-FROM-ZERO",          // ROUNDED phrase
  "BACKGROUND-COLOR",        // screen description entry
  "BACKWARD",                // INSPECT statement
  "BELL",                    // screen description entry and SET attribute statement
  "BINARY-ENCODING",         // USAGE clause and FLOAT-DECIMAL clause
  "BLINK",                   // screen description entry and SET attribute statement
  "BYTE",                    // CONVERT intrinsic function
  "BYTES",                   // RECORD clause
  "BYTE-LENGTH",             // constant entry
  "CAPACITY",                // OCCURS clause
  "CENTER",                  // COLUMN clause
  "CLASSIFICATION",          // OBJECT-COMPUTER paragraph
  "CURRENT",                 // MODULE-NAME intrinsic function
  "CYCLE",                   // EXIT statement
  "DECIMAL-ENCODING",        // USAGE clause and FLOAT-DECIMAL clause
  "EOL",                     // ERASE clause in a screen description entry
  "EOS",                     // ERASE clause in a screen description entry
  "ENTRY-CONVENTION",        // OPTIONS paragraph
  "ERASE",                   // screen description entry
  "EXPANDS",                 // class-specifier and interface-specifier of the REPOSITORY paragraph
  "FLOAT-BINARY",            // OPTIONS paragraph
  "FLOAT-DECIMAL",           // OPTIONS paragraph
  "FOREGROUND-COLOR",        // screen description entry
  "FOREVER",                 // RETRY phrase
  "FULL",                    // screen description entry
  "HEX",                     // CONVERT intrinsic function
  "HIGH-ORDER-LEFT",         // FLOAT-BINARY clause, FLOAT-DECIMAL clause, and USAGE clause
  "HIGH-ORDER-RIGHT",        // FLOAT-BINARY clause, FLOAT-DECIMAL clause, and USAGE clause
  "HIGHLIGHT",               // screen description entry and SET attribute statement
  "IGNORING",                // READ statement
  "IMPLEMENTS",              // FACTORY paragraph and OBJECT paragraph
  "INITIALIZED",             // ALLOCATE statement and OCCURS clause
  "INTERMEDIATE",            // OPTIONS paragraph
  "INTRINSIC",               // function-specifier of the REPOSITORY paragraph
  "LC_ALL",                  // SET statement
  "LC_COLLATE",              // SET statement
  "LC_CTYPE",                // SET statement
  "LC_MESSAGES",             // SET statement
  "LC_MONETARY",             // SET statement
  "LC_NUMERIC",              // SET statement
  "LC_TIME",                 // SET statement
  "LOWLIGHT",                // screen description entry and SET attribute statement
  "MANUAL",                  // LOCK MODE clause
  "MULTIPLE",                // LOCK ON phrase
  "NAT",                     // CONVERT intrinsic function
  "NEAREST-AWAY-FROM-ZERO",  // INTERMEDIATE ROUNDING clause and ROUNDED phrase
  "NEAREST-EVEN",            // INTERMEDIATE ROUNDING clause and ROUNDED phrase
  "NEAREST-TOWARD-ZERO",     // INTERMEDIATE ROUNDING clause and ROUNDED phrase
  "NONE",                    // DEFAULT clause
  "NORMAL",                  // STOP statement
  "NUMBERS",                 // COLUMN clause and LINE clause
  "ONLY",                    // Object-view, SHARING clause, SHARING phrase, and USAGE clause
  "PARAGRAPH",               // EXIT statement
  "PREFIXED",                // DYNAMIC LENGTH STRUCTURE clause
  "PREVIOUS",                // READ statement
  "PROHIBITED",              // INTERMEDIATE ROUNDING clause and ROUNDED phrase
  "RECURSIVE",               // PROGRAM-ID paragraph
  "RELATION",                // VALIDATE-STATUS clause
  "REQUIRED",                // screen description entry
  "REVERSE-VIDEO",           // screen description entry and SET attribute statement
  "ROUNDING",                // OPTIONS paragraph
  "SECONDS",                 // RETRY phrase, CONTINUE statement
  "SECURE",                  // screen description entry
  "SHORT",                   // DYNAMIC LENGTH STRUCTURE clause
  "SIGNED",                  // DYNAMIC LENGTH STRUCTURE clause and USAGE clause
  "STACK",                   // MODULE-NAME intrinsic function
  "STANDARD-BINARY",         // ARITHMETIC clause
  "STANDARD-DECIMAL",        // ARITHMETIC clause
  "STATEMENT",               // RESUME statement
  "STEP",                    // OCCURS clause
  "STRONG",                  // TYPEDEF clause
  "STRUCTURE",               // DYNAMIC LENGTH STRUCTURE clause
  "SYMBOL",                  // CURRENCY clause
  "TOP-LEVEL",               // MODULE-NAME intrinsic function
  "TOWARD-GREATER",          // ROUNDED phrase
  "TOWARD-LESSER",           // ROUNDED phrase
  "TRUNCATION",              // INTERMEDIATE ROUNDING clause and ROUNDED phrase
  "UCS-4",                   // ALPHABET clause
  "UNDERLINE",               // screen description entry and SET attribute statement
  "UNSIGNED",                // USAGE clause
  "UTF-8",                   // ALPHABET clause
  "UTF-16",                  // ALPHABET clause
  "YYYYDDD",                 // ACCEPT statement
  "YYYYMMDD",                // ACCEPT statement
};

// Is the input a COBOL word, per ISO/IEC 1989:2023 (E) ?
// We add a few GCC-specific keywords, and our supported IBM keywords.
bool
iso_cobol_word( const std::string& name, bool include_context ) {
  auto ok = 1 == reserved_words.count(name);
  if( include_context && !ok ) {
    ok = 1 == context_sensitive_words.count(name);
  }
  return ok;
}
