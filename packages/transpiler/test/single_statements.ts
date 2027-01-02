/* eslint-disable max-len */
import {expect} from "chai";
import {ITranspilerOptions} from "../src/types";
import {UniqueIdentifier} from "../src/unique_identifier";
import {runSingle} from "./_utils";

describe("Single statements", () => {
  const tests = [
    {abap: "BREAK-POINT.",                         js: `debugger;`,       skip: false, only: false},
    {abap: "BREAK username.",                      js: `debugger;`,       skip: false, only: false},
    {abap: "DATA foo TYPE i.",                     js: `let foo = new abap.types.Integer({qualifiedName: "I"});`,       skip: false, only: false},
    {abap: "DATA ref TYPE REF TO i.",              js: `let ref = new abap.types.DataReference(new abap.types.Integer({qualifiedName: "I"}));`,       skip: false},
    {abap: "foo = 2.",                             js: "foo.set(abap.IntegerFactory.get(2));",                      skip: false},
    {abap: "foo = bar + 2.",                       js: "foo.set(abap.operators.add(bar,abap.IntegerFactory.get(2)));",             skip: false},
    {abap: "foo = bar - 2.",                       js: "foo.set(abap.operators.minus(bar,abap.IntegerFactory.get(2)));",           skip: false},
    {abap: "foo = bar * 2.",                       js: "foo.set(abap.operators.multiply(bar,abap.IntegerFactory.get(2)));",        skip: false},
    {abap: "foo = bar / 2.",                       js: "foo.set(abap.operators.divide(bar,abap.IntegerFactory.get(2)));",          skip: false},
    {abap: "foo = bar + moo.",                     js: "foo.set(abap.operators.add(bar,moo));",                    skip: false},
    // a constructor expression in the middle of an arithmetic chain is one
    // operand, not its own children: hoisting them for precedence used to
    {abap: "foo = ( 1 - 2 ) * CONV f( 3 ) / 256.", js: `foo.set(abap.operators.divide(abap.operators.multiply(abap.operators.minus(abap.IntegerFactory.get(1),abap.IntegerFactory.get(2)),new abap.types.Float({qualifiedName: "F"}).set(abap.IntegerFactory.get(3))),new abap.types.Integer().set(256)));`, skip: false},
    // the second CONV in one expression has no inferred type recorded for
    // it, so the built-in name has to be enough on its own
    {abap: "foo = CONV f( 1 ) + CONV f( 2 ).",     js: `foo.set(abap.operators.add(new abap.types.Float({qualifiedName: "F"}).set(abap.IntegerFactory.get(1)),new abap.types.Float({qualifiedName: "F"}).set(abap.IntegerFactory.get(2))));`, skip: false},
    {abap: "DATA foo TYPE i VALUE 2.",             js: `let foo = new abap.types.Integer({qualifiedName: "I"});\nfoo.set(2);`, skip: false},
    {abap: "IF foo = bar. ENDIF.",                 js: "if (abap.compare.eq(foo, bar)) {\n}",       skip: false},
    {abap: "IF foo EQ bar. ENDIF.",                js: "if (abap.compare.eq(foo, bar)) {\n}",       skip: false},
    {abap: "IF foo CP 'bar*'. ENDIF.",             js: "if (abap.compare.cp(foo, abap.CharacterFactory.get(4, 'bar*'))) {\n}",    skip: false},
    {abap: "IF item IS INITIAL AND NOT ( foo = bar AND bar = moo ). ENDIF.",             js: "if (abap.compare.initial(item) && !(abap.compare.eq(foo, bar) && abap.compare.eq(bar, moo))) {\n}",    skip: false},
    {abap: "CONTINUE.",                            js: "continue;",                                 skip: false},
    {abap: "IMPORT variscreens = lt_variscreens FROM MEMORY ID '%_SCRNR_%'.",                       js: `abap.statements.importCluster({medium: "MEMORY", id: abap.CharacterFactory.get(9, '%_SCRNR_%'), parameters: {"VARISCREENS": lt_variscreens}});`, skip: false},
    {abap: "CASE bar. ENDCASE.",                   js: "let unique1 = bar;",                        skip: false},
    {abap: "DATA foo TYPE c.",                     js: "let foo = new abap.types.Character(1);",     skip: false},
    {abap: "DATA foo TYPE string.",                js: `let foo = new abap.types.String({qualifiedName: "STRING"});`,      skip: false},
    {abap: "DATA foo TYPE c LENGTH 2.",            js: "let foo = new abap.types.Character(2});",                 skip: true},
    {abap: "DATA foo TYPE c LENGTH 2 VALUE 'fo'.", js: "let foo = new abap.types.Character(2);\nfoo.set('fo');", skip: true},
    {abap: "DATA bar TYPE p LENGTH 4.",            js: "let bar = new abap.types.Packed({length: 4, decimals: 0});",       skip: false},
    {abap: "foo = 'fo'.",                          js: "foo.set(abap.CharacterFactory.get(2, 'fo'));",                         skip: false},
    {abap: "foo = 'moo'(005).",                    js: "foo.set(abap.CharacterFactory.get(3, 'moo'));",                        skip: false},
    {abap: "foo = |fo|.",                          js: "foo.set(new abap.types.String().set(`fo`));",                                       skip: false},
    {abap: "foo = |fo{ 2 }|.",                     js: "foo.set(new abap.types.String().set(`fo${abap.templateFormatting(abap.IntegerFactory.get(2))}`));", skip: false},
    {abap: "foo = `fo`.",                          js: "foo.set(new abap.types.String().set(`fo`));",     skip: false},
    {abap: "foo = bar+1.",                         js: "foo.set(bar.getOffset({offset: 1}));",            skip: false},
    {abap: "foo = bar(1).",                        js: "foo.set(bar.getOffset({length: 1}));",            skip: false},
    {abap: "foo = bar+1(1).",                      js: "foo.set(bar.getOffset({offset: 1, length: 1}));", skip: false},
    {abap: "IF foo IS INITIAL. ENDIF.",            js: "if (abap.compare.initial(foo)) {\n}",             skip: false},
    {abap: "IF foo IS NOT INITIAL. ENDIF.",        js: "if (abap.compare.initial(foo) === false) {\n}",   skip: false},
    {abap: "IF NOT foo IS INITIAL. ENDIF.",        js: "if (abap.compare.initial(foo) === false) {\n}",   skip: false},
    {abap: "DO. ENDDO.",                           js: "for (;;) {\n}",                                   skip: true},
    {abap: "foo-bar = 2.",                         js: "foo.bar.set(2);",                           skip: true}, // hmm, will this kind of member access work?
    {abap: "SORT foo.",                            js: "abap.statements.sort(foo,{});",                  skip: false},
    {abap: "SORT foo DESCENDING.",                 js: "abap.statements.sort(foo,{descending: true});",  skip: false},
    {abap: "SORT foo BY field.",                   js: `abap.statements.sort(foo,{by: [{component: "field"}]});`,  skip: false},
    {abap: "SORT foo BY field1 field2.",           js: `abap.statements.sort(foo,{by: [{component: "field1"},{component: "field2"}]});`, skip: false},
    {abap: "SORT ct_matches BY offset length DESCENDING.", js: `abap.statements.sort(ct_matches,{by: [{component: "offset"},{component: "length", descending: true}]});`, skip: false},
    {abap: "WRITE foo.",                           js: "abap.statements.write(foo);",                    skip: false},
    {abap: "WRITE / foo.",                         js: "abap.statements.write(foo,{newLine: true});", skip: false},
    {abap: "INSERT 5 INTO tab INDEX sy-tabix.", js: "abap.statements.insertInternal({data: abap.IntegerFactory.get(5), index: abap.builtin.sy.get().tabix, table: tab});", skip: false},
    {abap: "RETURN.",                                 js: "return;",                                   skip: false}, // todo, hmm? some more to be added here
    {abap: "method( ).",                              js: "await this.method();",                            skip: false},
    {abap: "foo->method( ).",                         js: "await (foo.get() ?? abap.throwRefIsInitial()).method();",                       skip: false},
    {abap: "foo->method( 1 ).",                       js: "await foo.get().method(abap.IntegerFactory.get(1));",             skip: true}, // todo, hmm, need to know the default parameter name?
    {abap: "foo->method( bar = 2 moo = 1 ).",         js: "await (foo.get() ?? abap.throwRefIsInitial()).method({bar: abap.IntegerFactory.get(2), moo: abap.IntegerFactory.get(1)});",       skip: false},
    {abap: "moo = foo->method( ).",                   js: "abap.setMethodResult(moo, (await (foo.get() ?? abap.throwRefIsInitial()).method()));", skip: false},
    {abap: "FORM foo. ENDFORM.",                      js: "async function foo(INPUT) {\n}\nabap.Forms['PROG-ZFOOBAR-FOO'] = foo;",                       skip: false},
    {abap: "PERFORM foo.",                            js: "await foo({});",                       skip: false},
    {abap: "PERFORM foo IN PROGRAM zsdfsd.",                        js: `if (abap.Forms['PROG-ZSDFSD-FOO'] === undefined) { if (Object.keys(abap.Forms).some(k => k.startsWith('PROG-ZSDFSD-'))) { if (abap.Classes['CX_SY_DYN_CALL_ILLEGAL_FORM'.trimEnd()] === undefined) { throw \"CX_SY_DYN_CALL_ILLEGAL_FORM not found\"; } else { throw await new abap.Classes['CX_SY_DYN_CALL_ILLEGAL_FORM'.trimEnd()]().constructor_(); } } else { if (abap.Classes['CX_SY_PROGRAM_NOT_FOUND'.trimEnd()] === undefined) { throw \"CX_SY_PROGRAM_NOT_FOUND not found\"; } else { throw await new abap.Classes['CX_SY_PROGRAM_NOT_FOUND'.trimEnd()]().constructor_(); } } }\nawait abap.Forms['PROG-ZSDFSD-FOO']({});`,                       skip: false},
    {abap: "PERFORM foo in program zsdfsd.",                        js: `if (abap.Forms['PROG-ZSDFSD-FOO'] === undefined) { if (Object.keys(abap.Forms).some(k => k.startsWith('PROG-ZSDFSD-'))) { if (abap.Classes['CX_SY_DYN_CALL_ILLEGAL_FORM'.trimEnd()] === undefined) { throw \"CX_SY_DYN_CALL_ILLEGAL_FORM not found\"; } else { throw await new abap.Classes['CX_SY_DYN_CALL_ILLEGAL_FORM'.trimEnd()]().constructor_(); } } else { if (abap.Classes['CX_SY_PROGRAM_NOT_FOUND'.trimEnd()] === undefined) { throw \"CX_SY_PROGRAM_NOT_FOUND not found\"; } else { throw await new abap.Classes['CX_SY_PROGRAM_NOT_FOUND'.trimEnd()]().constructor_(); } } }\nawait abap.Forms['PROG-ZSDFSD-FOO']({});`,                       skip: false},
    {abap: "PERFORM foo in program (var) changing moo.",            js: `if (abap.Forms['PROG-' + $var.get().trimEnd() + '-FOO'] === undefined) { if (Object.keys(abap.Forms).some(k => k.startsWith('PROG-' + $var.get().trimEnd() + '-'))) { if (abap.Classes['CX_SY_DYN_CALL_ILLEGAL_FORM'.trimEnd()] === undefined) { throw \"CX_SY_DYN_CALL_ILLEGAL_FORM not found\"; } else { throw await new abap.Classes['CX_SY_DYN_CALL_ILLEGAL_FORM'.trimEnd()]().constructor_(); } } else { if (abap.Classes['CX_SY_PROGRAM_NOT_FOUND'.trimEnd()] === undefined) { throw \"CX_SY_PROGRAM_NOT_FOUND not found\"; } else { throw await new abap.Classes['CX_SY_PROGRAM_NOT_FOUND'.trimEnd()]().constructor_(); } } }\nawait abap.Forms['PROG-' + $var.get().trimEnd() + '-FOO']({"moo": moo});`,                       skip: false},
//    {abap: "PERFORM ('ASDF') IN PROGRAM ('ASDF') TABLES bar.",      js: `throw new Error("PerformTranspiler FormName not found");`,                       skip: false},
    {abap: "DATA foo TYPE STANDARD TABLE OF string.",
      js: `let foo = abap.types.TableFactory.construct(new abap.types.String({qualifiedName: "STRING"}), {"withHeader":false,"keyType":"DEFAULT","primaryKey":{"name":"primary_key","type":"STANDARD","isUnique":false,"keyFields":[]},"secondary":[]}, "");`,         skip: false},
    {abap: "SPLIT foo AT bar INTO TABLE moo.",            js: "abap.statements.split({source: foo, at: bar, table: moo});",    skip: false},
    {abap: "SPLIT |blah| AT '.' INTO lv_major lv_minor.", js: "abap.statements.split({source: new abap.types.String().set(`blah`), at: abap.CharacterFactory.get(1, '.'), targets: [lv_major,lv_minor]});",    skip: false},
    {abap: "WRITE |moo|.",                            js: "abap.statements.write(new abap.types.String().set(`moo`));",                                  skip: false},
    {abap: "DELETE foo WHERE bar = 2.",               js: "await abap.statements.deleteInternal(foo,{where: async (I) => {return abap.compare.eq(I.bar, abap.IntegerFactory.get(2));}});", skip: false},
    {abap: "DELETE ADJACENT DUPLICATES FROM foo.",    js: "await abap.statements.deleteInternal(foo,{adjacent: true});",          skip: false},
    {abap: "DELETE ADJACENT DUPLICATES FROM foo COMPARING ALL FIELDS.", js: "await abap.statements.deleteInternal(foo,{adjacent: true,allFields: true});", skip: false},
    {abap: "DELETE foo INDEX 2.",                     js: "await abap.statements.deleteInternal(foo,{index: abap.IntegerFactory.get(2)});",       skip: false},
    {abap: "DELETE TABLE tab FROM <bar>.",            js: "await abap.statements.deleteInternal(tab,{fromValue: fs_bar_});",           skip: false},
    {abap: "* comment",                               js: "// * comment",                                                   skip: true},
    {abap: "ASSERT foo = bar.",                       js: "abap.statements.assert(abap.compare.eq(foo, bar));",             skip: false},
    {abap: "ASSERT sy-subrc = 0.",                    js: "abap.statements.assert(abap.compare.eq(abap.builtin.sy.get().subrc, abap.IntegerFactory.get(0)));",            skip: false},
    {abap: "ASSERT 0 = 1.",                           js: "abap.statements.assert(abap.compare.eq(abap.IntegerFactory.get(0), abap.IntegerFactory.get(1)));",                         skip: false},
    {abap: "APPEND lv_word TO lt_letters.",           js: "abap.statements.append({source: lv_word, target: lt_letters});",         skip: false},
    {abap: "WRITE |foo{ lines( lt_words ) }bar|.",    js: "abap.statements.write(new abap.types.String().set(`foo${abap.templateFormatting(abap.builtin.lines({val: lt_words}))}bar`));",  skip: false},
    {abap: "ASSERT 'a' < 'b'.",                       js: "abap.statements.assert(abap.compare.lt(abap.CharacterFactory.get(1, 'a'), abap.CharacterFactory.get(1, 'b')));",    skip: false},
    {abap: "rs_response-body = 'hello'.",             js: "rs_response.get().body.set(abap.CharacterFactory.get(5, 'hello'));",                  skip: false},
    {abap: "TYPES foo TYPE c.",                       js: "",                                                      skip: false}, // yes, skip TYPES
    {abap: "IF ls_request-body = ''.\nENDIF.",        js: "if (abap.compare.eq(ls_request.get().body, abap.CharacterFactory.get(1, ''))) {\n}",  skip: false},
    {abap: "CONCATENATE 'foo' 'bar' INTO target.",    js: "abap.statements.concatenate({source: [abap.CharacterFactory.get(3, 'foo'), abap.CharacterFactory.get(3, 'bar')], target: target});", skip: false},
    {abap: "CONCATENATE foo bar INTO tg SEPARATED BY space.",    js: "abap.statements.concatenate({source: [foo, bar], target: tg, separatedBy: abap.builtin.space});", skip: false},
    {abap: "CONCATENATE foo bar INTO tg IN BYTE MODE.",    js: "abap.statements.concatenate({source: [foo, bar], target: tg, byteMode: true});", skip: false},
    {abap: "zcl_bar=>do_something( ).",               js: "await abap.Classes['ZCL_BAR'].do_something();",                               skip: false},
    {abap: "SET BIT foo OF bar.",                     js: "abap.statements.setBit(foo, bar);",                     skip: false},
    {abap: "SET BIT foo OF bar TO moo.",              js: "abap.statements.setBit(foo, bar, moo);",                skip: false},
    {abap: "GET BIT foo OF bar INTO moo.",            js: "abap.statements.getBit(foo, bar, moo);",                skip: false},
    {abap: "WRITE sy-index.",                         js: "abap.statements.write(abap.builtin.sy.get().index);",   skip: false},
    {abap: "FIELD-SYMBOLS <bar> TYPE i.",             js: `let fs_bar_ = new abap.types.FieldSymbol(new abap.types.Integer({qualifiedName: "I"}));`, skip: false},
    {abap: "ASSIGN da TO <name>.",                    js: "abap.statements.assign({target: fs_name_, source: da, keepSubrc: true});", skip: false},
    {abap: "ASSIGN <fs1> TO <fs2>.",                  js: "abap.statements.assign({target: fs_fs2_, source: fs_fs1_});",    skip: false},
    {abap: "ASSERT <name> = 1.",                      js: "abap.statements.assert(abap.compare.eq(fs_name_, abap.IntegerFactory.get(1)));", skip: false},
    {abap: "<name> = 1.",                             js: "fs_name_.set(abap.IntegerFactory.get(1));",                                      skip: false},
    {abap: "CONSTANTS c TYPE i VALUE 1.",             js: `let c = new abap.types.Integer({qualifiedName: "I"});\nc.set(1);`,           skip: false},
    {abap: "READ TABLE tab INDEX i INTO target.",          js: `abap.statements.readTable(tab,{index: i,
  into: target});`, skip: false},
    {abap: "READ TABLE tab INTO line WITH KEY field = 2.", js: `abap.statements.readTable(tab,{into: line,
  withKey: (i) => {return abap.compare.eq(i.field, abap.IntegerFactory.get(2));},
  withKeyValue: [{key: (i) => {return i.field}, value: abap.IntegerFactory.get(2)}],
  usesTableLine: false,
  withKeySimple: {"field": abap.IntegerFactory.get(2)}});`, skip: false},
    {abap: "READ TABLE tab INDEX i ASSIGNING <nam>.",      js: `abap.statements.readTable(tab,{index: i,
  assigning: fs_nam_});`,   skip: false},
    {abap: "READ TABLE <lt_indices> WITH KEY ('PROGRAM_NDX') = lv_program_ndx ASSIGNING <ls_alert_by_index>.",
      js: `abap.statements.readTable(fs_lt_indices_,{assigning: fs_ls_alert_by_index_,
  withKey: (i) => {return abap.compare.eq(i.program_ndx, lv_program_ndx);},
  withKeyValue: [{key: (i) => {return i.program_ndx}, value: lv_program_ndx}],
  usesTableLine: false,
  withKeySimple: {"program_ndx": lv_program_ndx}});`,   skip: false},

    {abap: "MODIFY result INDEX 1 FROM 4.",           js: "abap.statements.modifyInternal(result,{index: abap.IntegerFactory.get(1),from: abap.IntegerFactory.get(4)});",   skip: false},
    {abap: "WRITE |foo| && |bar| && |baz|.",
      js: "abap.statements.write(abap.operators.concat([new abap.types.String().set(`foo`),new abap.types.String().set(`bar`),new abap.types.String().set(`baz`)]));", skip: false},
    {abap: "WRITE |foo| && |bar|.",                   js: "abap.statements.write(abap.operators.concat(new abap.types.String().set(`foo`),new abap.types.String().set(`bar`)));",                 skip: false},
    {abap: "WRITE zcl_name=>c_maxbits.",              js: "abap.statements.write(abap.Classes['ZCL_NAME'].c_maxbits);",            skip: false},
    {abap: "WRITE |`|.",                              js: "abap.statements.write(new abap.types.String().set(`\\``));",                         skip: false},
    {abap: "ASSERT NOT act IS INITIAL.",              js: "abap.statements.assert(abap.compare.initial(act) === false);", skip: false},
    {abap: "* comment",                               js: "",                    skip: false},
    {abap: "\" comment",                              js: "",                    skip: false},
    {abap: "WRITE '@KERNEL let arr = 2;'.",           js: "let arr = 2;",        skip: false},
    {abap: "WRITE foo->bar.",                         js: "abap.statements.write(foo.get().bar);",        skip: false},
    {abap: "type->type_kind = 2.",                    js: "type.get().type_kind.set(abap.IntegerFactory.get(2));",         skip: false},
    {abap: "REPLACE ALL OCCURRENCES OF |\\n| IN lv_norm WITH | |.",              js: `abap.statements.replace({target: lv_norm, all: true, with: new abap.types.String().set(\` \`), of: new abap.types.String().set(\`\\n\`)});`,         skip: false},
    {abap: "CONDENSE lv_norm.",                                                  js: "abap.statements.condense(lv_norm, {nogaps: false});",         skip: false},
    {abap: "FIND FIRST OCCURRENCE OF |bar| IN |foobar| MATCH OFFSET lv_offset.",
      js: "abap.statements.find(new abap.types.String().set(`foobar`), {find: new abap.types.String().set(`bar`), first: true, offset: lv_offset});", skip: false},
    {abap: "FIND FIRST OCCURRENCE OF cl_abap_char_utilities=>cr_lf IN iv_string.",
      js: `abap.statements.find(iv_string, {find: abap.Classes['CL_ABAP_CHAR_UTILITIES'].cr_lf, first: true});`, skip: false},
    {abap: "FIND FIRST OCCURRENCE OF REGEX 'b+c' IN 'abcd' MATCH COUNT lv_cnt MATCH LENGTH lv_len.",
      js: "abap.statements.find(abap.CharacterFactory.get(4, 'abcd'), {regex: abap.CharacterFactory.get(3, 'b+c'), first: true, count: lv_cnt, length: lv_len});", skip: false},
    {abap: "FIND REGEX '11(\\w+)22' IN '11abc22' SUBMATCHES lv_host.",
      js: "abap.statements.find(abap.CharacterFactory.get(7, '11abc22'), {regex: abap.CharacterFactory.get(9, '11(\\\\w+)22'), submatches: [lv_host]});", skip: false},
    {abap: "SHIFT lv_bitbyte LEFT DELETING LEADING '0 '.", js: `abap.statements.shift(lv_bitbyte, {direction: 'LEFT',deletingLeading: abap.CharacterFactory.get(2, '0 ')});`, skip: false},
    {abap: "SHIFT lv_temp BY 1 PLACES LEFT.", js: `abap.statements.shift(lv_temp, {direction: 'LEFT',places: abap.IntegerFactory.get(1)});`, skip: false},
    {abap: "SHIFT lv_temp UP TO '/' LEFT.", js: `abap.statements.shift(lv_temp, {direction: 'LEFT',to: abap.CharacterFactory.get(1, '/')});`, skip: false},
    {abap: "TRANSLATE rv_spras TO UPPER CASE.", js: `abap.statements.translate(rv_spras, "UPPER");`, skip: false},
    {abap: "TRANSLATE rv_spras TO LOWER CASE.", js: `abap.statements.translate(rv_spras, "LOWER");`, skip: false},
    {abap: "DESCRIBE FIELD <lg_line> LENGTH lv_length IN CHARACTER MODE.", js: `abap.statements.describe({field: fs_lg_line_, length: lv_length, mode: 'CHARACTER'});`, skip: false},
    {abap: "DESCRIBE FIELD <lg_line> LENGTH lv_length IN BYTE MODE.", js: `abap.statements.describe({field: fs_lg_line_, length: lv_length, mode: 'BYTE'});`, skip: false},
    {abap: "DESCRIBE FIELD tab TYPE type.", js: `abap.statements.describe({field: tab, type: type});`,    skip: false},
    {abap: "foo = 2 ** 2.",   js: `foo.set(abap.operators.power(abap.IntegerFactory.get(2),abap.IntegerFactory.get(2)));`,                skip: false},
    {abap: "foo = 5 DIV 2.",  js: `foo.set(abap.operators.div(abap.IntegerFactory.get(5),abap.IntegerFactory.get(2)));`,                  skip: false},
    {abap: "foo+5(1) = 'A'.", js: `new abap.OffsetLength(foo, {offset: 5, length: 1}).set(abap.CharacterFactory.get(1, 'A'));`, skip: false},
    {abap: "foo(1) = 'a'.",   js: "new abap.OffsetLength(foo, {length: 1}).set(abap.CharacterFactory.get(1, 'a'));",            skip: false},
    {abap: "foo+1 = 'a'.",    js: "new abap.OffsetLength(foo, {offset: 1}).set(abap.CharacterFactory.get(1, 'a'));",            skip: false},
    {abap: "foo+1(1) = 'a'.", js: "new abap.OffsetLength(foo, {offset: 1, length: 1}).set(abap.CharacterFactory.get(1, 'a'));", skip: false},
    {abap: "foo(bar) = 'a'.", js: "new abap.OffsetLength(foo, {length: bar}).set(abap.CharacterFactory.get(1, 'a'));",    skip: false},
    {abap: "IF iv_cd = '' OR iv_cd = '.'.\nENDIF.", js: "if (abap.compare.eq(iv_cd, abap.CharacterFactory.get(1, '')) || abap.compare.eq(iv_cd, abap.CharacterFactory.get(1, '.'))) {\n}", skip: false},
    {abap: "TRY. ENDTRY.", js: ``,    skip: false, only: false},
    {abap: "MESSAGE e058(00) WITH 'Value_1' 'Value_2' 'Value_3' 'Value_4' INTO lv_dummy.",
      js: `await abap.statements.message({into: lv_dummy, id: "00", number: "058", type: "E", with: [abap.CharacterFactory.get(7, 'Value_1'),abap.CharacterFactory.get(7, 'Value_2'),abap.CharacterFactory.get(7, 'Value_3'),abap.CharacterFactory.get(7, 'Value_4')]});`, skip: false},
    {abap: "MESSAGE ID sy-msgid TYPE 'S' NUMBER sy-msgno WITH sy-msgv1 sy-msgv2 sy-msgv3 sy-msgv4 INTO rv_text.",
      js: `await abap.statements.message({into: rv_text, id: abap.builtin.sy.get().msgid, type: abap.CharacterFactory.get(1, 'S'), number: abap.builtin.sy.get().msgno, with: [abap.builtin.sy.get().msgv1,abap.builtin.sy.get().msgv2,abap.builtin.sy.get().msgv3,abap.builtin.sy.get().msgv4]});`, skip: false},
    {abap: "RAISE EXCEPTION instance.", js: `throw instance.get();`, skip: false},
    {abap: "CLASS ltcl_test DEFINITION DEFERRED.", js: ``, skip: false},
    {abap: "CLASS sdfsdf DEFINITION LOCAL FRIENDS ltcl_test ltcl_split_text.", js: ``, skip: false},
    {abap: "FIELDS foo.", js: ``, skip: false},
    {abap: "FORM foo DEFINITION.", js: ``, skip: false},
    {abap: "INTERFACE zif_foo DEFERRED PUBLIC.", js: ``, skip: false},
    {abap: "INTERFACE zif_foo LOAD.", js: ``, skip: false},
    {abap: "TYPE-POOL zfoo.", js: ``, skip: false},
    {abap: "SET RUN TIME ANALYZER ON.", js: ``, skip: false},
    {abap: "SET RUN TIME CLOCK RESOLUTION LOW.", js: `abap.statements.setRunTimeClock("LOW");`, skip: false},
    {abap: "WAIT UP TO 1 SECONDS.", js: `await abap.statements.wait({seconds: abap.IntegerFactory.get(1)});`, skip: false},
    {abap: "if_bar~field = 2.",                      js: `if_bar$field.set(abap.IntegerFactory.get(2));`, skip: false},
    {abap: "IF if_bar~field IS NOT INITIAL. ENDIF.", js: `if (abap.compare.initial(if_bar$field) === false) {\n}`, skip: false},
    {abap: "FUNCTION-POOL zopenabap.", js: ``, skip: false},
    {abap: "INCLUDE lzopenabaptop.", js: `// transpiler TODO: INCLUDE lzopenabaptop\n`, skip: false},

    {abap: "CALL FUNCTION 'BAR' DESTINATION 'MOO'.",
      js: `await abap.statements.callFunction({name:'BAR',extra:{"INTERNAL_FILENAME": "zfoobar.prog.abap","INTERNAL_LINE": 1},destination:'MOO'});`, skip: false},
    {abap: `CALL FUNCTION 'BAR' DESTINATION 'MOO' EXPORTING foo = boo.`,
      js: `await abap.statements.callFunction({name:'BAR',extra:{"INTERNAL_FILENAME": "zfoobar.prog.abap","INTERNAL_LINE": 1},destination:'MOO',exporting: {foo: boo}});`, skip: false},
    {abap: `CALL FUNCTION 'BAR' STARTING NEW TASK 'foo' CALLING return_info ON END OF TASK EXPORTING foo = boo.`,
      js: `abap.statements.callFunction({name:'BAR',extra:{"INTERNAL_FILENAME": "zfoobar.prog.abap","INTERNAL_LINE": 1},calling:this.return_info,exporting: {foo: boo}});`, skip: false},

    {abap: `RECEIVE RESULTS FROM FUNCTION 'BAR' IMPORTING param = val.`,
      js: `abap.statements.receive({name:'BAR',importing: {param: val}});`, skip: false},
    {abap: `RECEIVE RESULTS FROM FUNCTION 'Z_ABAPGIT_SERIALIZE_PARALLEL'
      IMPORTING
        ev_result             = lv_result
        ev_path               = lv_path
      EXCEPTIONS
        error                 = 1
        system_failure        = 2 MESSAGE lv_mess
        communication_failure = 3 MESSAGE lv_mess
        OTHERS = 4.`,
    js: `abap.statements.receive({name:'Z_ABAPGIT_SERIALIZE_PARALLEL',importing: {ev_result: lv_result, ev_path: lv_path}});`},

    {abap: "super->method( ).",      js: `await super.method();`, skip: false},
    {abap: "super->constructor( ).", js: `await super.constructor_();`, skip: false},

    {abap: "SELECT SINGLE * FROM t100 INTO ls_result.",
      js: `await abap.statements.select(ls_result, {select: "SELECT * FROM " + abap.buildDbTableName("t100") + " UP TO 1 ROWS"});`},
    {abap: `SELECT DISTINCT item~matnr AS matnr
      FROM vbap AS item
      INNER JOIN vbak AS header ON header~vbeln = item~vbeln
      INTO TABLE result.`,
      js: `await abap.statements.select(result, {select: "SELECT DISTINCT \\"item\\".\\"matnr\\"AS matnr  FROM " + abap.buildDbTableName("vbap") + " AS item INNER JOIN " + abap.buildDbTableName("vbak") + " AS header ON \\"header\\".\\"vbeln\\" = item~vbeln"});`},
    {abap: "SELECT * FROM t100 INTO TABLE lt_result ORDER BY msgnr.",
      js: `await abap.statements.select(lt_result, {select: "SELECT * FROM " + abap.buildDbTableName("t100") + " ORDER BY \\"msgnr\\""});`},
    {abap: "SELECT * FROM t100 INTO TABLE lt_result UP TO 2 ROWS.",
      js: `await abap.statements.select(lt_result, {select: "SELECT * FROM " + abap.buildDbTableName("t100") + " UP TO " + abap.IntegerFactory.get(2).get() + " ROWS"});`},
    {abap: `SELECT * FROM t100 INTO TABLE lt_result WHERE msgnr = '123'.`,
      js: `await abap.statements.select(lt_result, {select: "SELECT * FROM " + abap.buildDbTableName("t100") + " WHERE \\"msgnr\\" = '123'"});`},
    {abap: "SELECT * FROM (mv_table) INTO TABLE lt_tab.",
      js: `await abap.statements.select(lt_tab, {select: "SELECT * FROM " + abap.buildDbTableName(mv_table.get().trimEnd().toLowerCase()) + ""});`},
    {abap: "SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb = lv_arbgb.",
      js: `await abap.statements.select(ls_result, {select: "SELECT * FROM " + abap.buildDbTableName("t100") + " WHERE \\"arbgb\\" = '" + abap.sqlEscape(lv_arbgb) + "' UP TO 1 ROWS"});`},
    {abap: "select count( * ) from /foo/bar into bar.",
      js: `await abap.statements.select(bar, {select: "SELECT count( * )  from " + abap.buildDbTableName("/foo/bar") + ""});`},
    {abap: "SELECT * FROM sflight INTO CORRESPONDING FIELDS OF TABLE mt_sflight UP TO 10 ROWS ORDER BY carrid.",
      js: `await abap.statements.select(mt_sflight, {select: "SELECT * FROM " + abap.buildDbTableName("sflight") + " UP TO " + abap.IntegerFactory.get(10).get() + " ROWS ORDER BY \\"carrid\\""});`},
    {abap: "SELECT * FROM sflight INNER JOIN scarr AS carrier ON carrier~carrid = sflight~carrid INTO CORRESPONDING FIELDS OF TABLE mt_sflight_join WHERE sflight~carrid = 'AA' ORDER BY sflight~fldate.",
      js: `await abap.statements.select(mt_sflight_join, {select: "SELECT * FROM " + abap.buildDbTableName("sflight") + " INNER JOIN " + abap.buildDbTableName("scarr") + " AS carrier ON \\"carrier\\".\\"carrid\\" = sflight~carrid WHERE \\"sflight\\".\\"carrid\\" = 'AA' ORDER BY \\"sflight\\".\\"fldate\\""});`},
    {abap: "SELECT * FROM t100 APPENDING CORRESPONDING FIELDS OF TABLE res WHERE arbgb = 'ZAG_UNIT_TEST'.",
      js: `await abap.statements.select(res, {select: "SELECT * FROM " + abap.buildDbTableName("t100") + " WHERE \\"arbgb\\" = 'ZAG_UNIT_TEST'"}, {appending: true});`},
    {abap: "SELECT * FROM t100 INTO TABLE res WHERE substring( arbgb, 8, 1 ) <> '-'.",
      js: `await abap.statements.select(res, {select: "SELECT * FROM " + abap.buildDbTableName("t100") + " WHERE substring(\\"arbgb\\", 8, 1) <> '-'"});`},
    {abap: "SELECT * FROM t100 INTO TABLE res WHERE substring( arbgb, 1, 3 ) IN @lr_range.",
      js: `await abap.statements.select(res, {select: "SELECT * FROM " + abap.buildDbTableName("t100") + " WHERE " + abap.expandIN("substring(\\"arbgb\\", 1, 3)", lr_range, true) + ""});`},
    {abap: "SELECT * FROM t100 AS a INTO TABLE res WHERE upper( a~text ) = @lv_text.",
      js: `await abap.statements.select(res, {select: "SELECT * FROM " + abap.buildDbTableName("t100") + " AS a WHERE upper(\\"a\\".\\"text\\") = '" + abap.sqlEscape(lv_text) + "'"});`},

    {abap: "INSERT INTO zopentest VALUES ls_row.", js: `await abap.statements.insertDatabase("zopentest", {"values": ls_row});`},
    {abap: "INSERT t100 FROM ls_t100.", js: `await abap.statements.insertDatabase("t100", {"values": ls_t100});`},
    {abap: "ASSERT NOT foo EQ bar.",     js: `abap.statements.assert(!abap.compare.eq(foo, bar));`, skip: false},
    {abap: "GET REFERENCE OF blah INTO ref.", js: `abap.statements.getReference(ref, blah);`, skip: false},
    {abap: `GET REFERENCE OF <item> INTO lr_stack_top.`, js: `abap.statements.getReference(lr_stack_top, fs_item_);`, skip: false},
    {abap: "CONVERT DATE lv_date TIME lv_time INTO TIME STAMP lv_timestamp TIME ZONE lv_utc.",
      js: `abap.statements.convert({date: lv_date,time: lv_time,zone: lv_utc}, {stamp: lv_timestamp});`, skip: false},
    {abap: "CONVERT TIME STAMP iv_val TIME ZONE lv_utc INTO DATE lv_date TIME lv_time.",
      js: `abap.statements.convert({stamp: iv_val,zone: lv_utc}, {date: lv_date,time: lv_time});`, skip: false},
    {abap: "COMMIT WORK.",     js: `await abap.statements.commit();`, skip: false},
    {abap: "COMMIT WORK AND WAIT.", js: `await abap.statements.commit({"wait": true});`, skip: false},
    {abap: "COMMIT CONNECTION mycon.", js: `await abap.statements.commit({"connection": "MYCON"});`, skip: false},
    {abap: "COMMIT CONNECTION 'mycon'.", js: `await abap.statements.commit({"connection": "MYCON"});`, skip: false},
    {abap: "COMMIT CONNECTION (mycon).", js: `await abap.statements.commit({"connection": mycon.get().trimEnd().toUpperCase()});`, skip: false},
    {abap: "ROLLBACK CONNECTION mycon.", js: `await abap.statements.rollback({"connection": "MYCON"});`, skip: false},
    {abap: "ROLLBACK CONNECTION (mycon).", js: `await abap.statements.rollback({"connection": mycon.get().trimEnd().toUpperCase()});`, skip: false},
    {abap: `INSERT 1 INTO TABLE tab.`, js: `abap.statements.insertInternal({data: abap.IntegerFactory.get(1), table: tab});`, skip: false},
    {abap: "ROLLBACK WORK.",   js: `await abap.statements.rollback();`, skip: false},
    {abap: "MOVE-CORRESPONDING foo TO bar.", js: `abap.statements.moveCorresponding(foo, bar);`, skip: false},
    {abap: "ASSERT 5 IN bar.", js: `abap.statements.assert(abap.compare.in(abap.IntegerFactory.get(5), bar));`, skip: false},
    {abap: "INSERT INITIAL LINE INTO tab ASSIGNING <row> INDEX 1.", js: `abap.statements.insertInternal({initial: true, index: abap.IntegerFactory.get(1), assigning: fs_row_, table: tab});`, skip: false},
    {abap: "DELETE lt_log_temp WHERE msg-level < iv_min_level.", js: `await abap.statements.deleteInternal(lt_log_temp,{where: async (I) => {return abap.compare.lt(I.msg.get().level, iv_min_level);}});`, skip: false},
    {abap: "ASSIGN lv_x TO <lv_y> CASTING.", js: `abap.statements.assign({target: fs_lv_y_, source: lv_x, keepSubrc: true, casting: true});`, skip: false},

    {abap: `CALL TRANSFORMATION id
    OPTIONS value_handling = 'accept_data_loss'
    SOURCE XML iv_string
    RESULT data = rs_xml.`, js: `if (abap.Classes['KERNEL_CALL_TRANSFORMATION'] === undefined) throw new Error("CallTransformation, kernel class missing");
await abap.Classes['KERNEL_CALL_TRANSFORMATION'].call({name: "id",sourceXML: iv_string,options: {value_handling:abap.CharacterFactory.get(16, 'accept_data_loss')},result: {data:rs_xml}});`},
    {abap: `CALL TRANSFORMATION id
      OPTIONS initial_components = 'suppress'
      SOURCE data = is_data
      RESULT XML rv_xml.`, js: `if (abap.Classes['KERNEL_CALL_TRANSFORMATION'] === undefined) throw new Error("CallTransformation, kernel class missing");
await abap.Classes['KERNEL_CALL_TRANSFORMATION'].call({name: "id",resultXML: rv_xml,options: {initial_components:abap.CharacterFactory.get(8, 'suppress')},source: {data:is_data}});`},
    {abap: `CALL TRANSFORMATION id
      OPTIONS value_handling = 'accept_data_loss'
      SOURCE XML mi_xml_doc
      RESULT (lt_rtab).`, js: `if (abap.Classes['KERNEL_CALL_TRANSFORMATION'] === undefined) throw new Error("CallTransformation, kernel class missing");
await abap.Classes['KERNEL_CALL_TRANSFORMATION'].call({name: "id",sourceXML: mi_xml_doc,options: {value_handling:abap.CharacterFactory.get(16, 'accept_data_loss')},result: (lt_rtab)});`},
    {abap: `CALL TRANSFORMATION id
      SOURCE XML mi_xml_doc
      RESULT (lt_rtab[]).`, js: `if (abap.Classes['KERNEL_CALL_TRANSFORMATION'] === undefined) throw new Error("CallTransformation, kernel class missing");
await abap.Classes['KERNEL_CALL_TRANSFORMATION'].call({name: "id",sourceXML: mi_xml_doc,result: (lt_rtab)});`},
    {abap: `CALL TRANSFORMATION id
      OPTIONS initial_components = 'suppress'
      SOURCE (lt_stab)
      RESULT XML li_doc.`, js: `if (abap.Classes['KERNEL_CALL_TRANSFORMATION'] === undefined) throw new Error("CallTransformation, kernel class missing");
await abap.Classes['KERNEL_CALL_TRANSFORMATION'].call({name: "id",resultXML: li_doc,options: {initial_components:abap.CharacterFactory.get(8, 'suppress')},source: (lt_stab)});`},
    {abap: `CALL TRANSFORMATION id
SOURCE
  data   = <fs>
  fields = fields
RESULT XML writer.`, js: `if (abap.Classes['KERNEL_CALL_TRANSFORMATION'] === undefined) throw new Error("CallTransformation, kernel class missing");
await abap.Classes['KERNEL_CALL_TRANSFORMATION'].call({name: "id",resultXML: writer,source: {data:fs_fs_,fields:fields}});`},
    {abap: `
  CALL TRANSFORMATION id
      OPTIONS initial_components = 'suppress'
      value_handling = 'move'
      SOURCE (lt_stab)
      RESULT XML li_doc.`, js: `if (abap.Classes['KERNEL_CALL_TRANSFORMATION'] === undefined) throw new Error("CallTransformation, kernel class missing");
await abap.Classes['KERNEL_CALL_TRANSFORMATION'].call({name: "id",resultXML: li_doc,options: {initial_components:abap.CharacterFactory.get(8, 'suppress'),value_handling:abap.CharacterFactory.get(4, 'move')},source: (lt_stab)});`},

    {abap: "SCAN ABAP-SOURCE src TOKENS INTO tokens STATEMENTS INTO statements.", js: `if (abap.Classes['KERNEL_SCAN_ABAP_SOURCE'] === undefined) throw new Error("ScanAbapSource, kernel class missing");
await abap.Classes['KERNEL_SCAN_ABAP_SOURCE'].call({scan_abap_source: src, tokens_into: tokens, statements_into: statements});`},
    {abap: `SCAN ABAP-SOURCE source
  TOKENS INTO tokens
  STATEMENTS INTO statements
  WITH ANALYSIS
  WITH COMMENTS
  WITH PRAGMAS '*'.`, js: `if (abap.Classes['KERNEL_SCAN_ABAP_SOURCE'] === undefined) throw new Error("ScanAbapSource, kernel class missing");
await abap.Classes['KERNEL_SCAN_ABAP_SOURCE'].call({scan_abap_source: source, tokens_into: tokens, statements_into: statements, with_analysis: true, with_comments: true, with_pragmas: abap.CharacterFactory.get(1, '*')});`},

    {abap: `DATA tab TYPE SORTED TABLE OF i WITH UNIQUE KEY table_line.`,
      js: `let tab = abap.types.TableFactory.construct(new abap.types.Integer({qualifiedName: "I"}), {"withHeader":false,"keyType":"USER","primaryKey":{"name":"primary_key","type":"SORTED","isUnique":true,"keyFields":["TABLE_LINE"]},"secondary":[]}, "");`},
    {abap: `DATA foobar TYPE abap_bool.`,
      js: `let foobar = new abap.types.Character(1, {"qualifiedName":"ABAP_BOOL","ddicName":"ABAP_BOOL"});`},
    {abap: `DATA foobar TYPE sy-langu.`,
      js: `let foobar = new abap.types.Character(1, {"qualifiedName":"sy-langu","conversionExit":"ISOLA"});`},
    {abap: `APPEND INITIAL LINE TO <table>.`,
      js: `fs_table_.appendInitial();`},
    {abap: `WAIT FOR PUSH CHANNELS UNTIL lo_handler->message IS NOT INITIAL UP TO 10 SECONDS.`,
      js: `if (abap.Classes['KERNEL_PUSH_CHANNELS'] === undefined) throw new Error("Wait, kernel class missing");
await abap.Classes['KERNEL_PUSH_CHANNELS'].wait({seconds: abap.IntegerFactory.get(10),cond: () => {return abap.compare.initial(lo_handler.get().message) === false;}});`},
    {abap: `ADD 2 to foo.`,
      js: `foo.set(abap.operators.add(foo,abap.IntegerFactory.get(2)));`},
    {abap: `MULTIPLY foo by 2.`,
      js: `foo.set(abap.operators.multiply(foo,abap.IntegerFactory.get(2)));`},
    {abap: `DIVIDE foo by 2.`,
      js: `foo.set(abap.operators.divide(foo,abap.IntegerFactory.get(2)));`},
    {abap: `ASSIGN lv_test_ref->* TO <lv_test>.`,
      js: `abap.statements.assign({target: fs_lv_test_, source: lv_test_ref.dereference()});`},
    {abap: `LOOP AT mr_source_tree->* INTO ls_node. ENDLOOP.`,
      js: `for await (const unique1 of abap.statements.loop(mr_source_tree.dereference())) {
  ls_node.set(unique1);
}`},
    {abap: `LOOP AT foo ASSIGNING <fs>. ENDLOOP.`,
      js: `for await (const unique1 of abap.statements.loop(foo)) {
  fs_fs_.assign(unique1);
}`},
    {abap: `LOOP AT table ASSIGNING <n> USING KEY array_index WHERE path = 'hello1'. ENDLOOP.`,
      js: `for await (const unique1 of abap.statements.loop(table,{usingKey: "array_index",where: async (I) => {return abap.compare.eq(I.path, abap.CharacterFactory.get(6, 'hello1'));},topEquals: {"path": abap.CharacterFactory.get(6, 'hello1')}})) {
  fs_n_.assign(unique1);
}`},
    {abap: `LOOP AT mt_json_tree ASSIGNING <n> USING KEY (lv_tab_key) WHERE path = iv_parent_path. ENDLOOP.`,
      js: `for await (const unique1 of abap.statements.loop(mt_json_tree,{usingKey: lv_tab_key.get(),where: async (I) => {return abap.compare.eq(I.path, iv_parent_path);},topEquals: {"path": iv_parent_path}})) {
  fs_n_.assign(unique1);
}`},
    {abap: `lo_result->if_ci_test~navigate( ).`,
      js: `await (lo_result.get() ?? abap.throwRefIsInitial()).if_ci_test$navigate();`},
    {abap: `WRITE bar+30(*).`,
      js: `abap.statements.write(bar.getOffset({offset: 30}));`},
    {abap: `mi_merge->get_result( )-stage->count( ).`,
      js: `await ((await (mi_merge.get() ?? abap.throwRefIsInitial()).get_result()).get().stage.get() ?? abap.throwRefIsInitial()).count();`},

    {abap: `CREATE DATA dref TYPE STANDARD TABLE OF ('T000') WITH DEFAULT KEY.`,
      js: `abap.statements.createData(dref,{"name": 'T000',"table": true});`},
    {abap: `CREATE DATA dref TYPE STANDARD TABLE OF (mv_tab) WITH DEFAULT KEY.`,
      js: `abap.statements.createData(dref,{"name": mv_tab.get(),"table": true});`},
    {abap: `CREATE DATA ref LIKE LINE OF <tab>.`,
      js: `abap.statements.createData(ref,{"likeLineOf": fs_tab_});`},
    {abap: `CREATE DATA abc1 TYPE HANDLE abc2.`,
      js: `if (abap.Classes['KERNEL_CREATE_DATA_HANDLE'] === undefined) throw new Error("CreateData, kernel class missing");
await abap.Classes['KERNEL_CREATE_DATA_HANDLE'].call({handle: abc2, dref: abc1});`},

    {abap: `ASSERT <fs> IS ASSIGNED.`,
      js: `abap.statements.assert(abap.compare.assigned(fs_fs_));`},
    {abap: `AUTHORITY-CHECK OBJECT 'ZFOOBAR' ID 'ACTVT' FIELD '03'.`,
      js: `if (abap.Classes['KERNEL_AUTHORITY_CHECK'] === undefined) throw new Error("AuthorityCheck, kernel class missing");
await abap.Classes['KERNEL_AUTHORITY_CHECK'].call({object: abap.CharacterFactory.get(7, 'ZFOOBAR'),fields: [{id: abap.CharacterFactory.get(5, 'ACTVT'), field: abap.CharacterFactory.get(2, '03')}]});`},

    {abap: `AUTHORITY-CHECK OBJECT obj FOR USER usr ID id1 FIELD val1 ID id2 DUMMY.`,
      js: `if (abap.Classes['KERNEL_AUTHORITY_CHECK'] === undefined) throw new Error("AuthorityCheck, kernel class missing");
await abap.Classes['KERNEL_AUTHORITY_CHECK'].call({object: obj,user: usr,fields: [{id: id1, field: val1}, {id: id2, dummy: true}]});`},

    {abap: `CALL METHOD bar RECEIVING field = field.`,
      js: `abap.setMethodResult(field, await bar());`},
    {abap: `CALL METHOD bar->name( ).`,
      js: `await (bar.get() ?? abap.throwRefIsInitial()).name();`},
    {abap: `CALL METHOD bar->name.`,
      js: `await (bar.get() ?? abap.throwRefIsInitial()).name();`},

    {abap: `lo_sdescr->get_component_type(
  EXPORTING
    p_name      = rs_node_type-target_field_name
  RECEIVING
    p_descr_ref = rs_node_type-dd
  EXCEPTIONS
    component_not_found = 4 ).`,
    js: `try {
  abap.setMethodResult(rs_node_type.get().dd, await (lo_sdescr.get() ?? abap.throwRefIsInitial()).get_component_type({p_name: rs_node_type.get().target_field_name}));
  abap.builtin.sy.get().subrc.set(0);
} catch (e) {
  if (e.classic) {
    switch (e.classic.toUpperCase()) {
      case "COMPONENT_NOT_FOUND": abap.builtin.sy.get().subrc.set(4); break;
    }
  } else {
    throw e;
  }
}`},

    {abap: `MODIFY ztab FROM TABLE tab.`,
      js: `await abap.statements.modifyDatabase("ztab", {"table": tab});`},
    {abap: `MODIFY (mv_table) FROM TABLE <fs>.`,
      js: `await abap.statements.modifyDatabase(mv_table.get().trimEnd().toLowerCase(), {"table": fs_fs_});`},

    {abap: "DELETE zqueue FROM @ls_queue.",
      js: `await abap.statements.deleteDatabase("zqueue", {"from": ls_queue});`, skip: false},
    {abap: `DELETE zqueue FROM TABLE lt_queue.`,
      js: `await abap.statements.deleteDatabase("zqueue", {"table": lt_queue});`},

    {abap: `DELETE ct_files
      WHERE item IS INITIAL
      AND NOT ( file-path = zif=>c_dir
      AND file-filename = zif=>c_dot ).`,
    js: `await abap.statements.deleteInternal(ct_files,{where: async (I) => {return abap.compare.initial(I.item) && !(abap.compare.eq(I.file.get().path, abap.Classes['ZIF'].c_dir) && abap.compare.eq(I.file.get().filename, abap.Classes['ZIF'].c_dot));}});`},

    {abap: "lo_foo ?= lo_bar.", js: 'await abap.statements.cast(lo_foo, lo_bar, {"INTERNAL_FILENAME": "zfoobar.prog.abap","INTERNAL_LINE": 1});', skip: false},

    {abap: "RETRY.", js: `throw new Error("RETRY, not supported, transpiler");`, skip: false},
    {abap: "RESUME.", js: `throw new Error("RESUME, not supported, transpiler");`, skip: false},

    {abap: "STOP.", js: `throw new Error("STOP, not supported, transpiler");`, skip: false},
    {abap: "SET CURSOR FIELD foo.", js: `throw new Error("SET CURSOR, not supported, transpiler");`, skip: false},
    {abap: "SUM.", js: `throw new Error("SUM, not supported, transpiler");`, skip: false},
    {abap: "FORMAT RESET.", js: ``, skip: false},
    {abap: "RESERVE 1 LINES.", js: `throw new Error("RESERVE, not supported, transpiler");`, skip: false},
    {abap: "NEW-PAGE NO-TITLE LINE-SIZE 80.", js: `throw new Error("NEW-PAGE, not supported, transpiler");`, skip: false},
    {abap: "HIDE gv_id.", js: ``, skip: false},
    {abap: "AT USER-COMMAND.", js: `throw new Error("AT USER-COMMAND, not supported, transpiler");`, skip: false},
    {abap: "AT PF5.", js: `throw new Error("AT PFnn, not supported, transpiler");`, skip: false},
    {abap: "BACK.", js: `throw new Error("BACK, not supported, transpiler");`, skip: false},
    {abap: "POSITION 10.", js: `throw new Error("POSITION, not supported, transpiler");`, skip: false},
    {abap: "SCROLL LIST TO FIRST PAGE.", js: `throw new Error("SCROLL LIST, not supported, transpiler");`, skip: false},
    {abap: "MODIFY CURRENT LINE FIELD VALUE mark FROM space.", js: `throw new Error("MODIFY LINE, not supported, transpiler");`, skip: false},
    {abap: "WINDOW STARTING AT 1 1 ENDING AT 40 10.", js: `throw new Error("WINDOW, not supported, transpiler");`, skip: false},
    {abap: "SET LEFT SCROLL-BOUNDARY COLUMN 10.", js: `throw new Error("SET LEFT SCROLL-BOUNDARY, not supported, transpiler");`, skip: false},
    {abap: "SET MARGIN 5.", js: `throw new Error("SET MARGIN, not supported, transpiler");`, skip: false},
    {abap: "SET USER-COMMAND 'BACK'.", js: `throw new Error("SET USER-COMMAND, not supported, transpiler");`, skip: false},
    {abap: "GET CURSOR FIELD lv_field LINE lv_line.", js: `throw new Error("GET CURSOR, not supported, transpiler");`, skip: false},
    {abap: "GET PF-STATUS lv_status.", js: `throw new Error("GET PF-STATUS, not supported, transpiler");`, skip: false},
    {abap: "SUPPRESS DIALOG.", js: `throw new Error("SUPPRESS DIALOG, not supported, transpiler");`, skip: false},
    {abap: "REFRESH CONTROL 'TC' FROM SCREEN '0100'.", js: `throw new Error("REFRESH CONTROL, not supported, transpiler");`, skip: false},
    {abap: "CALL DIALOG 'ZDIALOG' EXPORTING foo FROM bar.", js: `throw new Error("CALL DIALOG, not supported, transpiler");`, skip: false},
    {abap: "FIELD foo MODULE check_foo.", js: `throw new Error("FIELD, not supported, transpiler");`, skip: false},
    {abap: "MODULE check_foo.", js: `throw new Error("MODULE, not supported, transpiler");`, skip: false},
    {abap: "CALL SELECTION-SCREEN 500 STARTING AT 10 5.", js: `throw new Error("CALL SELECTION-SCREEN, not supported, transpiler");`, skip: false},
    {abap: "CONTROLS tab TYPE TABSTRIP.", js: `throw new Error("Controls, not supported, transpiler");`, skip: false},
    {abap: "CONTROLS tc TYPE TABLEVIEW USING SCREEN 100.", js: `throw new Error("Controls, not supported, transpiler");`, skip: false},
    {abap: "CREATE OBJECT lo_excel 'EXCEL.APPLICATION'.", js: `throw new Error("CREATE OBJECT OLE, not supported, transpiler");`, skip: false},
    {abap: "CALL METHOD OF lo_excel 'Workbooks' = lo_books.", js: `throw new Error("CALL METHOD OF, not supported, transpiler");`, skip: false},
    {abap: "GET PROPERTY OF lo_excel 'ActiveSheet' = lo_sheet.", js: `throw new Error("GET PROPERTY, not supported, transpiler");`, skip: false},
    {abap: "SET PROPERTY OF lo_excel 'Visible' = 1.", js: `throw new Error("SET PROPERTY, not supported, transpiler");`, skip: false},
    {abap: "FREE OBJECT lo_excel.", js: `throw new Error("FREE OBJECT, not supported, transpiler");`, skip: false},
    {abap: "SKIP.", js: `abap.statements.skip();`, skip: false},
    {abap: "SKIP 2.", js: `abap.statements.skip({lines: abap.IntegerFactory.get(2)});`, skip: false},
    {abap: "SKIP TO LINE 3.", js: `abap.statements.skip({toLine: abap.IntegerFactory.get(3)});`, skip: false},

    {abap: "SET EXTENDED CHECK OFF.", js: ``, skip: false},
    {abap: "SET BLANK LINES ON.", js: `throw new Error("SET BLANK LINES, not supported, transpiler");`, skip: false},
    {abap: "ADD-CORRESPONDING foo TO bar.", js: `throw new Error("ADD-CORRESPONDING, not supported, transpiler");`, skip: false},
    {abap: "SUBTRACT-CORRESPONDING foo FROM bar.", js: `throw new Error("SUBTRACT-CORRESPONDING, not supported, transpiler");`, skip: false},
    {abap: "PACK foo TO bar.", js: `throw new Error("PACK, not supported, transpiler");`, skip: false},
    {abap: "ASSIGN LOCAL COPY OF foo TO <fs>.", js: `throw new Error("ASSIGN LOCAL COPY, not supported, transpiler");`, skip: false},
    {abap: "CONVERT TEXT lv_text INTO SORTABLE CODE lv_code.", js: `throw new Error("CONVERT TEXT, not supported, transpiler");`, skip: false},
    {abap: "SET COUNTRY 'US'.", js: `throw new Error("SET COUNTRY, not supported, transpiler");`, skip: false},
    {abap: "CONTEXTS ctx.", js: `throw new Error("CONTEXTS, not supported, transpiler");`, skip: false},
    {abap: "DEMAND foo = bar FROM CONTEXT ctx.", js: `throw new Error("DEMAND, not supported, transpiler");`, skip: false},
    {abap: "SUPPLY foo = bar TO CONTEXT ctx.", js: `throw new Error("SUPPLY, not supported, transpiler");`, skip: false},
    {abap: "COMMUNICATION INIT ID lv_id DESTINATION lv_dest.", js: `throw new Error("COMMUNICATION, not supported, transpiler");`, skip: false},
    {abap: "TOP-OF-PAGE.", js: `throw new Error("TOP-OF-PAGE, not supported, transpiler");`, skip: false},
    {abap: "END-OF-PAGE.", js: `throw new Error("END-OF-PAGE, not supported, transpiler");`, skip: false},
    {abap: "FIELD-GROUPS header.", js: `throw new Error("FIELD-GROUPS, not supported, transpiler");`, skip: false},
    {abap: "INSERT foo bar INTO header.", js: `throw new Error("INSERT INTO field group, not supported, transpiler");`, skip: false},
    {abap: "EXTRACT header.", js: `throw new Error("EXTRACT, not supported, transpiler");`, skip: false},
    {abap: "NODES spfli.", js: `throw new Error("NODES, not supported, transpiler");`, skip: false},
    {abap: "GET spfli LATE.", js: `throw new Error("GET, not supported, transpiler");`, skip: false},
    {abap: "PUT spfli.", js: `throw new Error("PUT, not supported, transpiler");`, skip: false},
    {abap: "REJECT 'SPFLI'.", js: `throw new Error("REJECT, not supported, transpiler");`, skip: false},
    {abap: "CHECK SELECT-OPTIONS.", js: `throw new Error("CHECK SELECT-OPTIONS, not supported, transpiler");`, skip: false},
    {abap: "INFOTYPES 0001.", js: `throw new Error("INFOTYPES, not supported, transpiler");`, skip: false},
    {abap: "DELETE FROM DATABASE indx(zz) ID 'FOO'.", js: `abap.statements.deleteCluster({medium: "DATABASE", table: "INDX", area: "ZZ", id: abap.CharacterFactory.get(3, 'FOO')});`, skip: false},
    {abap: "IMPORT foo = bar FROM INTERNAL TABLE itab.", js: `throw new Error("Import, transpiler todo");`, skip: false},
    {abap: "EXPORT foo = bar TO INTERNAL TABLE itab.", js: `throw new Error("Export, transpiler todo");`, skip: false},
    {abap: "GENERATE REPORT lv_name.", js: `throw new Error("GENERATE REPORT, not supported, transpiler");`, skip: false},
    {abap: "LOAD REPORT lv_name PART 'HEAD' INTO lt_head.", js: `throw new Error("LOAD REPORT, not supported, transpiler");`, skip: false},
    {abap: "GENERATE DYNPRO ls_h lt_f lt_e lt_m ID lv_id MESSAGE lv_mess LINE lv_line WORD lv_word.", js: `throw new Error("GENERATE DYNPRO, not supported, transpiler");`, skip: false},
    {abap: "IMPORT DYNPRO ls_h lt_f lt_e lt_m ID lv_id.", js: `throw new Error("IMPORT DYNPRO, not supported, transpiler");`, skip: false},
    {abap: "EXPORT DYNPRO ls_h lt_f lt_e lt_m ID lv_id.", js: `throw new Error("EXPORT DYNPRO, not supported, transpiler");`, skip: false},
    {abap: "DELETE DYNPRO lv_id.", js: `throw new Error("DELETE DYNPRO, not supported, transpiler");`, skip: false},
    {abap: "IMPORT NAMETAB ls_header lt_fields ID lv_name.", js: `throw new Error("IMPORT NAMETAB, not supported, transpiler");`, skip: false},

    {abap: "delete foo where instance->field_type not in types.",
      js: `await abap.statements.deleteInternal(foo,{where: async (I) => {return !abap.compare.in(I.instance.get().field_type, types);}});`, skip: false},

    {abap: "READ REPORT name INTO text STATE 'A'.",
      js: `await abap.statements.readReport(name, {into: text,state: abap.CharacterFactory.get(1, 'A')});`, skip: false},
    // EML is lowered onto a kernel class: begin with the statement's targets
    // (the statement boundary), then one call per operation, with the names
    // as strings and the tables and targets as they are
    {abap: "READ ENTITY zfoo ALL FIELDS WITH keys RESULT result.",
      js: `if (abap.Classes['KERNEL_RAP_EML'] === undefined) throw new Error("ReadEntities, kernel class missing");
await abap.Classes['KERNEL_RAP_EML'].begin({bdef: new abap.types.String().set("ZFOO")});
await abap.Classes['KERNEL_RAP_EML'].read({bdef: new abap.types.String().set("ZFOO"), entity: new abap.types.String().set("ZFOO"), keys: keys, fields: new abap.types.String().set("*"), result: result});`, skip: false},
    {abap: "MODIFY ENTITY zfoo CREATE FROM input.",
      js: `if (abap.Classes['KERNEL_RAP_EML'] === undefined) throw new Error("ModifyEntities, kernel class missing");
await abap.Classes['KERNEL_RAP_EML'].begin({bdef: new abap.types.String().set("ZFOO")});
await abap.Classes['KERNEL_RAP_EML'].modify({bdef: new abap.types.String().set("ZFOO"), entity: new abap.types.String().set("ZFOO"), operation: new abap.types.String().set("CREATE"), rows: input});`, skip: false},
    {abap: `MODIFY ENTITIES OF zi_note ENTITY Note
      CREATE FROM lt_create
      UPDATE FROM lt_update
      DELETE FROM lt_delete
      EXECUTE Approve FROM lt_approve
      MAPPED ls_mapped FAILED ls_failed REPORTED ls_reported.`,
      js: `if (abap.Classes['KERNEL_RAP_EML'] === undefined) throw new Error("ModifyEntities, kernel class missing");
await abap.Classes['KERNEL_RAP_EML'].begin({bdef: new abap.types.String().set("ZI_NOTE"), mapped: ls_mapped, failed: ls_failed, reported: ls_reported});
await abap.Classes['KERNEL_RAP_EML'].modify({bdef: new abap.types.String().set("ZI_NOTE"), entity: new abap.types.String().set("NOTE"), operation: new abap.types.String().set("CREATE"), rows: lt_create});
await abap.Classes['KERNEL_RAP_EML'].modify({bdef: new abap.types.String().set("ZI_NOTE"), entity: new abap.types.String().set("NOTE"), operation: new abap.types.String().set("UPDATE"), rows: lt_update});
await abap.Classes['KERNEL_RAP_EML'].modify({bdef: new abap.types.String().set("ZI_NOTE"), entity: new abap.types.String().set("NOTE"), operation: new abap.types.String().set("DELETE"), rows: lt_delete});
await abap.Classes['KERNEL_RAP_EML'].execute({bdef: new abap.types.String().set("ZI_NOTE"), entity: new abap.types.String().set("NOTE"), action: new abap.types.String().set("APPROVE"), rows: lt_approve});`, skip: false},
    {abap: "MODIFY ENTITIES OF zi_note ENTITY Note CREATE AUTO FILL CID FIELDS ( NoteText Status ) WITH lt_create MAPPED ls_mapped.",
      js: `if (abap.Classes['KERNEL_RAP_EML'] === undefined) throw new Error("ModifyEntities, kernel class missing");
await abap.Classes['KERNEL_RAP_EML'].begin({bdef: new abap.types.String().set("ZI_NOTE"), mapped: ls_mapped});
await abap.Classes['KERNEL_RAP_EML'].modify({bdef: new abap.types.String().set("ZI_NOTE"), entity: new abap.types.String().set("NOTE"), operation: new abap.types.String().set("CREATE"), rows: lt_create, fields: new abap.types.String().set("NOTETEXT,STATUS"), auto_fill_cid: abap.CharacterFactory.get(1, 'X')});`, skip: false},
    {abap: "MODIFY ENTITIES OF zi_note ENTITY Note UPDATE SET FIELDS WITH lt_update FAILED ls_failed.",
      js: `if (abap.Classes['KERNEL_RAP_EML'] === undefined) throw new Error("ModifyEntities, kernel class missing");
await abap.Classes['KERNEL_RAP_EML'].begin({bdef: new abap.types.String().set("ZI_NOTE"), failed: ls_failed});
await abap.Classes['KERNEL_RAP_EML'].modify({bdef: new abap.types.String().set("ZI_NOTE"), entity: new abap.types.String().set("NOTE"), operation: new abap.types.String().set("UPDATE"), rows: lt_update, set_fields: abap.CharacterFactory.get(1, 'X')});`, skip: false},
    {abap: "MODIFY ENTITIES OF zi_note ENTITY Note EXECUTE Approve FROM lt_keys RESULT lt_result FAILED ls_failed.",
      js: `if (abap.Classes['KERNEL_RAP_EML'] === undefined) throw new Error("ModifyEntities, kernel class missing");
await abap.Classes['KERNEL_RAP_EML'].begin({bdef: new abap.types.String().set("ZI_NOTE"), failed: ls_failed});
await abap.Classes['KERNEL_RAP_EML'].execute({bdef: new abap.types.String().set("ZI_NOTE"), entity: new abap.types.String().set("NOTE"), action: new abap.types.String().set("APPROVE"), rows: lt_keys, result: lt_result});`, skip: false},
    {abap: "MODIFY ENTITIES OF zi_note ENTITY Note CREATE BY \\_Item FROM lt_items MAPPED ls_mapped.",
      js: `throw new Error("ModifyEntities BY, not supported, transpiler");`, skip: false},
    {abap: "MODIFY ENTITIES OPERATIONS lt_operations FAILED ls_failed.",
      js: `throw new Error("ModifyEntities OPERATIONS, not supported, transpiler");`, skip: false},
    {abap: `READ ENTITIES OF zi_note ENTITY Note
      FROM lt_keys RESULT lt_notes
      FIELDS ( NoteText ) WITH lt_more RESULT lt_texts
      FAILED ls_failed REPORTED ls_reported.`,
      js: `if (abap.Classes['KERNEL_RAP_EML'] === undefined) throw new Error("ReadEntities, kernel class missing");
await abap.Classes['KERNEL_RAP_EML'].begin({bdef: new abap.types.String().set("ZI_NOTE"), failed: ls_failed, reported: ls_reported});
await abap.Classes['KERNEL_RAP_EML'].read({bdef: new abap.types.String().set("ZI_NOTE"), entity: new abap.types.String().set("NOTE"), keys: lt_keys, result: lt_notes});
await abap.Classes['KERNEL_RAP_EML'].read({bdef: new abap.types.String().set("ZI_NOTE"), entity: new abap.types.String().set("NOTE"), keys: lt_more, fields: new abap.types.String().set("NOTETEXT"), result: lt_texts});`, skip: false},
    {abap: "READ ENTITIES OF zi_note ENTITY Note EXECUTE GetText FROM lt_keys RESULT lt_result.",
      js: `throw new Error("ReadEntities EXECUTE, not supported, transpiler");`, skip: false},
    {abap: "COMMIT ENTITIES.",
      js: `if (abap.Classes['KERNEL_RAP_EML'] === undefined) throw new Error("CommitEntities, kernel class missing");
await abap.Classes['KERNEL_RAP_EML'].commit({});`, skip: false},
    {abap: "COMMIT ENTITIES RESPONSE OF zi_note FAILED ls_failed REPORTED ls_reported.",
      js: `if (abap.Classes['KERNEL_RAP_EML'] === undefined) throw new Error("CommitEntities, kernel class missing");
await abap.Classes['KERNEL_RAP_EML'].commit({bdef: new abap.types.String().set("ZI_NOTE"), failed: ls_failed, reported: ls_reported});`, skip: false},
    {abap: "COMMIT ENTITIES BEGIN RESPONSE OF zi_note FAILED ls_failed REPORTED ls_reported.",
      js: `throw new Error("CommitEntities BEGIN, not supported, transpiler");`, skip: false},
    {abap: "COMMIT ENTITIES END.",
      js: `throw new Error("CommitEntities END, not supported, transpiler");`, skip: false},
    {abap: "COMMIT ENTITIES IN SIMULATION MODE.",
      js: `throw new Error("CommitEntities SIMULATION, not supported, transpiler");`, skip: false},
    {abap: "GET BADI lo_badi.", js: `throw new Error("GET BADI, not supported, transpiler");`, skip: false},
    {abap: "CALL BADI lo_badi->run EXPORTING iv_foo = lv_foo.", js: `throw new Error("CALL BADI, not supported, transpiler");`, skip: false},
    {abap: "RAISE ENTITY EVENT zi_foo~created FROM lt_events.", js: `throw new Error("RAISE ENTITY EVENT, not supported, transpiler");`, skip: false},
    {abap: "GET PERMISSIONS ONLY GLOBAL ENTITY zi_foo REQUEST ls_request RESULT ls_result FAILED ls_failed REPORTED ls_reported.", js: `throw new Error("GET PERMISSIONS, not supported, transpiler");`, skip: false},
    {abap: "ROLLBACK ENTITIES.",
      js: `if (abap.Classes['KERNEL_RAP_EML'] === undefined) throw new Error("RollbackEntities, kernel class missing");
await abap.Classes['KERNEL_RAP_EML'].rollback();`, skip: false},

    {abap: "WAIT UNTIL gv_semaphore = 'X'.",
      js: `await abap.statements.wait({cond: () => {return abap.compare.eq(gv_semaphore, abap.CharacterFactory.get(1, 'X'));}});`, skip: false},

    {abap: "MESSAGE lx_exception TYPE 'S' DISPLAY LIKE 'E'.",
      js: `await abap.statements.message({exceptionOrText: lx_exception, type: abap.CharacterFactory.get(1, 'S'), displayLike: abap.CharacterFactory.get(1, 'E')});`, skip: false},

    {abap: "select count( * ) from tab into res where enable_sqlite = abap_true.",
      js: `await abap.statements.select(res, {select: "SELECT count( * )  from " + abap.buildDbTableName("tab") + " WHERE \\"enable_sqlite\\" = '" + abap.sqlEscape(abap.builtin.abap_true) + "'"});`, skip: false},
    {abap: "select count( * ) from tab into res where ('enable_sqlite = abap_true').",
      js: `await abap.statements.select(res, {select: "SELECT count( * )  from " + abap.buildDbTableName("tab") + " WHERE \\"enable_sqlite\\" = 'X'"});`, skip: false},
    {abap: "CALL DATABASE PROCEDURE ('ZPROC') EXPORTING iv_foo = lv_foo IMPORTING ev_bar = lv_bar.", js: `throw new Error("CALL DATABASE PROCEDURE, not supported, transpiler");`, skip: false},
  ];

  for (const test of tests) {
    if (test.skip) {
      it.skip(test.abap, async () => {
        return;
      });
    } else if (test.only) {
      it.only(test.abap, async () => {
        UniqueIdentifier.reset();
        const options: ITranspilerOptions = {ignoreSyntaxCheck: true};
        expect(await runSingle(test.abap, options)).to.equal(test.js);
      });
    } else {
      it(test.abap, async () => {
        UniqueIdentifier.reset();
        const options: ITranspilerOptions = {ignoreSyntaxCheck: true};
        expect(await runSingle(test.abap, options)).to.equal(test.js);
      });
    }
  }

});
