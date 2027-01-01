import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";
import {MethodSourceTranspiler, SourceTranspiler} from "../expressions";
import {UnknownTypesEnum} from "../types";
import {ClassConstructors} from "../class_constructors";

export class SetHandlerTranspiler implements IStatementTranspiler {

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {
    const methods: string[] = [];
    let checks = "";
    let eventClass: string | undefined = undefined;
    let eventName: string | undefined = undefined;
    let forClass = "";

    for (const m of node.findDirectExpressions(abaplint.Expressions.MethodSource)) {
      // the handler method is registered as a reference, not called
      const msource = new MethodSourceTranspiler("", true, false).transpile(m, traversal).getCode().replace("await ", "");
      const lastDot = msource.lastIndexOf(".");
      const receiver = lastDot === -1 ? "this" : msource.substring(0, lastDot);
      methods.push(`{method: ${msource}, receiver: ${receiver}}`);
      checks += this.buildClassConstructorCheck(m, traversal);

      if (eventClass === undefined) {
        const nameToken = m.getLastToken();
        const scope = traversal.findCurrentScopeByToken(nameToken);
        const method = traversal.findMethodReference(nameToken, scope);
        if (method === undefined && traversal.options?.unknownTypes === UnknownTypesEnum.runtimeError) {
          // eg. a method of a void class
          return new Chunk().append(`throw new Error("SET HANDLER, ${nameToken.getStr()} not found");`, node, traversal);
        } else if (method?.def.isEventHandler() !== true) {
          throw new Error(`SetHandlerTranspiler: Method "${nameToken.getStr()}" is not an event handler`);
        }

        eventName = method.def.getEventName();
        eventClass = this.findEventClass(method.def, traversal, scope);
        if (eventClass === undefined) {
          return new Chunk().append(`throw new Error("Void type: ${method.def.getEventClass()?.toUpperCase()}");`, node, traversal);
        }
        forClass = this.findForClass(method.def, eventClass, traversal, scope);
      }
    }

    let f: string | undefined;
    const forExpression = node.findExpressionAfterToken("FOR");
    if (forExpression?.get() instanceof abaplint.Expressions.Source) {
      f = new SourceTranspiler().transpile(forExpression, traversal).getCode();
    } else {
      f = `"ALL"`;
    }

    let activation: string = "";
    const activationExpression = node.findExpressionAfterToken("ACTIVATION");
    if (activationExpression) {
      activation = ", " + new SourceTranspiler().transpile(activationExpression, traversal).getCode();
    }

    return new Chunk().appendString(checks).append(`abap.statements.setHandler({EVENT_NAME: "${eventName}", EVENT_CLASS: "${eventClass}"${forClass}}, [${methods.join(",")}], ${f}${activation});`, node, traversal);
  }

///////////////////////////////////////////////////////////////////////

  /** a static handler, class=>method, accesses the class: its class constructors run here, see ClassConstructors */
  private buildClassConstructorCheck(methodSource: abaplint.Nodes.ExpressionNode, traversal: Traversal): string {
    const [className, arrow, methodName] = methodSource.getChildren();
    if (!(className instanceof abaplint.Nodes.ExpressionNode) || !(className.get() instanceof abaplint.Expressions.ClassName)
        || arrow?.getFirstToken().getStr() !== "=>" || methodName === undefined) {
      return "";
    }
    const scope = traversal.findCurrentScopeByToken(className.getFirstToken());
    return ClassConstructors.checkForStaticMethod(className.concatTokens(), methodName.concatTokens().toUpperCase(), traversal, scope);
  }

  /** a handler FOR EVENT ... OF a subclass of the class declaring the event only reacts to that subclass */
  private findForClass(mdef: abaplint.Types.MethodDefinition, eventClass: string,
                       traversal: Traversal, scope: abaplint.ISpaghettiScopeNode | undefined): string {
    const own = traversal.findClassDefinition(mdef.getEventClass(), scope);
    if (own === undefined || traversal.buildInternalName(own.getName(), own) === eventClass) {
      return "";
    }
    let def: abaplint.IClassDefinition | undefined = own;
    let event = undefined;
    while (def !== undefined && event === undefined) {
      event = def.getEvents().find(e => e.getName().toUpperCase() === mdef.getEventName()?.toUpperCase());
      def = def.getSuperClass() ? traversal.findClassDefinition(def.getSuperClass(), scope) : undefined;
    }
    return `, FOR_CLASS: "${traversal.buildInternalName(own.getName(), own)}", STATIC: ${event?.isStatic() === true}`;
  }

  private findEventClass(mdef: abaplint.Types.MethodDefinition,
                         traversal: Traversal,
                         scope: abaplint.ISpaghettiScopeNode | undefined): string | undefined {

    let def: abaplint.IClassDefinition | abaplint.IInterfaceDefinition | undefined
      = traversal.findClassDefinition(mdef.getEventClass(), scope);
    if (def === undefined) {
      def = traversal.findInterfaceDefinition(mdef.getEventClass()!, scope);
    }

    // look through super classes
    while (def?.getSuperClass() !== undefined) {
      if (def.getEvents().find(e => e.getName().toUpperCase() === mdef.getEventName()?.toUpperCase())) {
        break;
      }
      def = traversal.findClassDefinition(def.getSuperClass(), scope);
    }

    if (def === undefined && traversal.options?.unknownTypes === UnknownTypesEnum.runtimeError) {
      // eg. FOR EVENT of a void class
      return undefined;
    } else if (def === undefined) {
      throw new Error(`SetHandlerTranspiler: findEventClass, class or interface "${mdef.getEventClass()}" not found`);
    }
    return traversal.buildInternalName(def.getName(), def);
  }

}
