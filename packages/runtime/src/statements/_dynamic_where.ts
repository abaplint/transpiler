import * as compare from "../compare";
import {FieldSymbol} from "../types";
import {throwError} from "../throw_error";

/* The condition of LOOP AT ... WHERE (cond), parsed into a tree and evaluated per row.
   The text is never executed: a part that is not an ABAP condition over the components
   of the row raises CX_SY_ITAB_DYN_LOOP, as on a system. */

type Evaluate = (name: string) => FieldSymbol | undefined;

type Token = {type: "word" | "fs" | "text" | "number" | "op" | "paren", value: string, upper: string};

type Operand =
  {kind: "component", path: string[]} |
  {kind: "literal", value: string | number} |
  {kind: "variable", name: string, path: string[]} |
  {kind: "fieldSymbol", name: string, path: string[]};

type Node =
  {kind: "and" | "or", left: Node, right: Node} |
  {kind: "not", node: Node} |
  {kind: "compare", operator: string, left: Operand, right: Operand} |
  {kind: "in", left: Operand, right: Operand} |
  {kind: "initial", left: Operand} |
  {kind: "between", left: Operand, low: Operand, high: Operand};

const OPERATORS: {[name: string]: string} = {
  "=": "eq", "EQ": "eq", "<>": "ne", "><": "ne", "NE": "ne",
  "<": "lt", "LT": "lt", ">": "gt", "GT": "gt",
  "<=": "le", "=<": "le", "LE": "le", ">=": "ge", "=>": "ge", "GE": "ge",
  "CO": "co", "CN": "cn", "CA": "ca", "NA": "na", "CS": "cs", "NS": "ns", "CP": "cp", "NP": "np",
};

const NAME = /^[a-z_][a-z0-9_]*$/;

function fail(): never {
  throwError("CX_SY_ITAB_DYN_LOOP");
}

function tokenize(condition: string): Token[] {
  const tokens: Token[] = [];
  let i = 0;
  const push = (type: Token["type"], value: string) => tokens.push({type, value, upper: value.toUpperCase()});

  while (i < condition.length) {
    const c = condition[i];
    if (/\s/.test(c)) {
      i++;
    } else if (c === "(" || c === ")") {
      push("paren", c);
      i++;
    } else if (c === "'" || c === "`") {
      let value = "";
      i++;
      for (;;) {
        if (i >= condition.length) {
          fail();
        } else if (condition[i] === c && condition[i + 1] === c) {
          value += c;
          i += 2;
        } else if (condition[i] === c) {
          i++;
          break;
        } else {
          value += condition[i++];
        }
      }
      push("text", value);
    } else {
      const fieldSymbol = condition.slice(i).match(/^<[\w/]+>(?:-[\w/]+)*/);
      const operator = condition.slice(i).match(/^(<=|>=|=<|=>|<>|><|<|>|=)/);
      const number = condition.slice(i).match(/^-?\d+(?![\w/])/);
      const word = condition.slice(i).match(/^[\w/]+(?:-[\w/]+)*/);
      if (fieldSymbol) {
        push("fs", fieldSymbol[0]);
        i += fieldSymbol[0].length;
      } else if (operator) {
        push("op", operator[0]);
        i += operator[0].length;
      } else if (number) {
        push("number", number[0]);
        i += number[0].length;
      } else if (word) {
        push("word", word[0]);
        i += word[0].length;
      } else {
        fail();
      }
    }
  }
  return tokens;
}

class Parser {
  private readonly tokens: Token[];
  private index = 0;

  public constructor(tokens: Token[]) {
    this.tokens = tokens;
  }

  public parse(): Node {
    const node = this.or();
    if (this.index !== this.tokens.length) {
      fail();
    }
    return node;
  }

  private peek(offset = 0): Token | undefined {
    return this.tokens[this.index + offset];
  }

  private isWord(value: string, offset = 0): boolean {
    const token = this.peek(offset);
    return token?.type === "word" && token.upper === value;
  }

  private next(): Token {
    const token = this.tokens[this.index++];
    if (token === undefined) {
      fail();
    }
    return token;
  }

  private expectWord(value: string) {
    if (this.isWord(value) === false) {
      fail();
    }
    this.index++;
  }

  private or(): Node {
    let left = this.and();
    while (this.isWord("OR")) {
      this.index++;
      left = {kind: "or", left, right: this.and()};
    }
    return left;
  }

  private and(): Node {
    let left = this.not();
    while (this.isWord("AND")) {
      this.index++;
      left = {kind: "and", left, right: this.not()};
    }
    return left;
  }

  private not(): Node {
    if (this.isWord("NOT")) {
      this.index++;
      return {kind: "not", node: this.not()};
    }
    if (this.peek()?.value === "(") {
      this.index++;
      const node = this.or();
      if (this.next().value !== ")") {
        fail();
      }
      return node;
    }
    return this.comparison();
  }

  private comparison(): Node {
    const left = this.component();

    if (this.isWord("IS")) {
      this.index++;
      let negate = false;
      if (this.isWord("NOT")) {
        this.index++;
        negate = true;
      }
      this.expectWord("INITIAL");
      const node: Node = {kind: "initial", left};
      return negate ? {kind: "not", node} : node;
    }

    let negate = false;
    if (this.isWord("NOT") && (this.isWord("IN", 1) || this.isWord("BETWEEN", 1))) {
      this.index++;
      negate = true;
    }

    let node: Node;
    if (this.isWord("IN")) {
      this.index++;
      node = {kind: "in", left, right: this.operand()};
    } else if (this.isWord("BETWEEN")) {
      this.index++;
      const low = this.operand();
      this.expectWord("AND");
      node = {kind: "between", left, low, high: this.operand()};
    } else {
      const token = this.next();
      const operator = OPERATORS[token.type === "op" ? token.value : token.upper];
      if (operator === undefined || (token.type !== "op" && token.type !== "word")) {
        fail();
      }
      node = {kind: "compare", operator, left, right: this.operand()};
    }
    return negate ? {kind: "not", node} : node;
  }

  /** the left side: a component of the row, or TABLE_LINE */
  private component(): Operand {
    const token = this.next();
    if (token.type !== "word") {
      fail();
    }
    return {kind: "component", path: token.value.toLowerCase().split("-")};
  }

  /** the right side: a literal, a data object or a field symbol, with its components */
  private operand(): Operand {
    const token = this.next();
    if (token.type === "text") {
      return {kind: "literal", value: token.value};
    } else if (token.type === "number") {
      return {kind: "literal", value: parseInt(token.value, 10)};
    } else if (token.type === "fs") {
      const [name, ...path] = token.value.toLowerCase().split("-");
      const inner = name.slice(1, -1);
      if (NAME.test(inner) === false) {
        fail();
      }
      return {kind: "fieldSymbol", name: "fs_" + inner + "_", path};
    } else if (token.type === "word") {
      const [name, ...path] = token.value.toLowerCase().split("-");
      if (NAME.test(name) === false) {
        fail();
      }
      return {kind: "variable", name, path};
    }
    fail();
  }
}

function components(value: any, path: string[]): any {
  for (const name of path) {
    if (value instanceof FieldSymbol) {
      value = value.getPointer();
    }
    const next = value?.get?.()?.[name];
    if (next === undefined) {
      fail();
    }
    value = next;
  }
  return value;
}

function resolve(operand: Operand, row: any, evaluate: Evaluate): any {
  switch (operand.kind) {
    case "literal":
      return operand.value;
    case "component": {
      let value = row[operand.path[0]];
      if (value === undefined) {
        fail();
      }
      value = components(value, operand.path.slice(1));
      return value;
    }
    case "variable":
    case "fieldSymbol": {
      // the name is an ABAP identifier, checked by the parser
      let value: any = evaluate(operand.name);
      if (value === undefined) {
        fail();
      }
      if (operand.path.length === 0 && value instanceof FieldSymbol) {
        value = value.getPointer();
        if (value === undefined) {
          throwError("CX_SY_ITAB_DYN_LOOP");
        }
      }
      return components(value, operand.path);
    }
    default:
      return fail();
  }
}

function evaluateNode(node: Node, row: any, evaluate: Evaluate): boolean {
  switch (node.kind) {
    case "and":
      return evaluateNode(node.left, row, evaluate) && evaluateNode(node.right, row, evaluate);
    case "or":
      return evaluateNode(node.left, row, evaluate) || evaluateNode(node.right, row, evaluate);
    case "not":
      return !evaluateNode(node.node, row, evaluate);
    case "initial":
      return compare.initial(resolve(node.left, row, evaluate));
    case "in":
      return compare.in(resolve(node.left, row, evaluate), resolve(node.right, row, evaluate));
    case "between":
      return compare.between(resolve(node.left, row, evaluate), resolve(node.low, row, evaluate), resolve(node.high, row, evaluate));
    case "compare":
      return (compare as any)[node.operator](resolve(node.left, row, evaluate), resolve(node.right, row, evaluate));
    default:
      return fail();
  }
}

/** parses the condition once; the returned function evaluates it for one row,
 *  the row given as its components, {table_line: row} for an unstructured row */
export function dynamicWhere(condition: string, evaluate: Evaluate): (row: any) => Promise<boolean> {
  if (evaluate === undefined) {
    throw new Error("Dynamic WHERE evaluation function is not defined");
  }
  const tree = new Parser(tokenize(condition)).parse();
  return async (row: any) => evaluateNode(tree, row, evaluate);
}
