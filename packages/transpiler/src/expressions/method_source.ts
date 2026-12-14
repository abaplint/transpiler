/* eslint-disable max-len */
import {Nodes, Expressions, Tokens, Visibility} from "@abaplint/core";
import {IExpressionTranspiler} from "./_expression_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";
import {FieldChainTranspiler} from ".";
import {UniqueIdentifier} from "../unique_identifier";

export class MethodSourceTranspiler implements IExpressionTranspiler {
  private prepend: string;
  private readonly privatePrefix: boolean;
  private readonly isCall: boolean;
  private readonly checkedParameters: string[];

  /** @param isCall set to false when building a reference to the method instead of calling it,
   *                eg. SET HANDLER, where the reference is not dereferenced until the event is raised
   *  @param checkedParameters for a dynamic method name, the parameters whose actual the runtime compares
   *                with the type of the formal, see abap.dynamicCallLookup */
  public constructor(prepend?: string, privatePrefix = false, isCall = true, checkedParameters: string[] = []) {
    this.prepend = (prepend || "") + "await ";
    this.privatePrefix = privatePrefix;
    this.isCall = isCall;
    this.checkedParameters = checkedParameters;
  }

  private checkedArgument(): string {
    if (this.checkedParameters.length === 0) {
      return "";
    }
    return ", [" + this.checkedParameters.map(p => JSON.stringify(p)).join(", ") + "]";
  }

  /** (name)=>: the class of a dynamic static call, a local class of the program first, as CREATE OBJECT ... TYPE (name),
   *  then a global class. name is the JS code of the name. Returns the JS name of a variable holding the class */
  private dynamicClass(name: string, ret: Chunk, traversal: Traversal): string {
    const id = UniqueIdentifier.get();
    ret.appendString(`const ${id} = abap.dynamicClassLookup("${traversal.buildPrefix()}", ${name});\n`);
    return id;
  }

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal): Chunk {
    const ret = new Chunk();
    const children = node.getChildren();
    let call: string = "";

    for (let i = 0; i < children.length; i++) {
      const child = children[i];
      const nextChild = children[i + 1];

      if (child.get() instanceof Expressions.ClassName) {
        call += traversal.lookupClassOrInterface(child.concatTokens(), child.getFirstToken());
      } else if (child.get() instanceof Expressions.Dynamic && nextChild?.concatTokens() === "=>") {
        const second = child.getChildren()[1];
        const illegalClass = traversal.lookupClassOrInterface("'CX_SY_DYN_CALL_ILLEGAL_CLASS'", child.getFirstToken(), true);
        const illegalMethod = traversal.lookupClassOrInterface("'CX_SY_DYN_CALL_ILLEGAL_METHOD'", child.getFirstToken(), true);
        if (second.get() instanceof Expressions.FieldChain && second instanceof Nodes.ExpressionNode) {
          const t = new FieldChainTranspiler(true).transpile(second, traversal).getCode();

          call = this.dynamicClass(t, ret, traversal);
          ret.appendString(`if (${call} === undefined) { if (${illegalClass} === undefined) { throw "CX_SY_DYN_CALL_ILLEGAL_CLASS not found"; } else {throw new ${illegalClass}(); } }\n`);
        } else if (second.get() instanceof Expressions.Constant) {
          // the constant as a value, a backslash in an absolute type name, '\CLASS=ZCL_FOO', is escaped
          call = this.dynamicClass(traversal.traverse(second).getCode() + ".get()", ret, traversal);
          ret.appendString(`if (${call} === undefined) { if (${illegalClass} === undefined) { throw "CX_SY_DYN_CALL_ILLEGAL_CLASS not found"; } else {throw new ${illegalClass}(); } }\n`);

          const name = children[i + 2];
          if (name.get() instanceof Expressions.AttributeName) {
            const suffix = "." + name.concatTokens().toLowerCase().replace("~", "$");
            ret.appendString(`if (${call + suffix} === undefined && ${illegalMethod} === undefined) { throw "CX_SY_DYN_CALL_ILLEGAL_METHOD not found"; }\n`);
            ret.appendString(`if (${call + suffix} === undefined) { throw new ${illegalMethod}(); }\n`);
          }
        } else {
          ret.appendString("MethodSourceTranspiler-Unexpected");
        }
      } else if (child.get() instanceof Expressions.Dynamic) {
        const second = child.getChildren()[1];
//        const lookupException = traversal.lookupClassOrInterface("'CX_SY_DYN_CALL_ILLEGAL_METHOD'", child.getFirstToken(), true);
        if (second.get() instanceof Expressions.FieldChain && second instanceof Nodes.ExpressionNode) {
          if (call.endsWith(".")) {
            call = call.substring(0, call.length - 1);
          }
          if (call === "") {
            call = "this";
          }

          call = `abap.dynamicCallLookup(${call}, ${traversal.traverse(second).getCode()}${this.checkedArgument()})`;
        } else if (second.get() instanceof Expressions.Constant) {
          if (call.endsWith(".")) {
            call = call.substring(0, call.length - 1);
          }
          if (call === "") {
            call = "this";
          }
          const methodName = second.getFirstToken().getStr().replace(/[\'\`]/g, "").toLowerCase().replace("~", "$").trimEnd();
          call = `abap.dynamicCallLookup(${call}, "${methodName}"${this.checkedArgument()})`;
        } else {
          ret.appendString("MethodSourceTranspiler-Unexpected");
        }
        /*
        ret.appendString(`if (${call} === undefined && ${lookupException} === undefined) { throw "CX_SY_DYN_CALL_ILLEGAL_METHOD not found"; }\n`);
        ret.appendString(`if (${call} === undefined) { throw new ${lookupException}(); }\n`);
        */
      } else if (child.get() instanceof Expressions.MethodName
          || child.get() instanceof Expressions.AttributeName) {
        const nameToken = child.getFirstToken();
        const scope = traversal.findCurrentScopeByToken(nameToken);
        const m = traversal.findMethodReference(nameToken, scope);
        if (i === 0) {
          this.prepend += "this.";
        }
        if (m) {
          call += Traversal.escapeNamespace(m.name.toLowerCase().replace("~", "$"));
        } else {
          const methodName = Traversal.escapeNamespace(child.concatTokens().toLowerCase().replace("~", "$"));
          call += methodName;
        }
      } else if (child.concatTokens() === "=>") {
        call += ".";
      } else if (child.concatTokens() === "->") {
        if (nextChild.get() instanceof Expressions.Dynamic) {
          // abap.dynamicCallLookup() raises CX_SY_REF_IS_INITIAL for an initial reference
          call += ".get()";
        } else if (this.isCall === false
            || call === "super"
            || Traversal.isMe(children[i - 1])) {
          // SET HANDLER only registers the method without calling it, and "me" or "super" cannot be initial
          call += ".get().";
        } else {
          // a call through an initial reference raises CX_SY_REF_IS_INITIAL
          call = "(" + call + ".get()" + Traversal.REF_IS_INITIAL + ").";
        }
      } else if (child.get() instanceof Expressions.FieldChain
          || child.get() instanceof Expressions.SourceField) {
        const nameToken = child.getFirstToken();
        const scope = traversal.findCurrentScopeByToken(nameToken);
        const m = traversal.findMethodReference(nameToken, scope);
        if (i === 0 && m) {
          this.prepend += "this.";
          if (this.privatePrefix && m.def.getVisibility() === Visibility.Private
              && m.def.isStatic() === false) { // todo: this is probably wrong?
            this.prepend += "#";
          }
        }

        call += traversal.traverse(child).getCode();
      } else if (child.get() instanceof Expressions.SourceFieldSymbol) {
        call += traversal.traverse(child).getCode();
      } else if (child.get() instanceof Expressions.ComponentName) {
        call += `["${child.concatTokens().toLowerCase()}"]`;
      } else if (child.get() instanceof Tokens.Dash) {
        call += '.get()';
      } else {
        ret.appendString("MethodSourceTranspiler-" + child.get().constructor.name + "-todo");
      }
    }

    ret.appendString(this.prepend);
    ret.appendString(call);

    return ret;
  }

}
