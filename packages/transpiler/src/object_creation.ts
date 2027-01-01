import * as abaplint from "@abaplint/core";
import {IClassNaming} from "./_class_lookup";
import {ClassConstructors} from "./class_constructors";
import {UniqueIdentifier} from "./unique_identifier";

/** The class of an object created by NEW, CREATE OBJECT, RAISE EXCEPTION or THROW. Creating the object runs the
 *  class constructors of the class first, then its instance constructor, see ClassConstructors */
export abstract class ClassToCreate {
  /** statements before the creation, empty if none */
  public abstract prepare(): string;

  /** the expression of the new instance, before its instance constructor runs */
  public abstract instantiate(): string;

  /** the expression of the new instance after its instance constructor ran with the parameters */
  public create(parameters: string): string {
    return `await ${this.instantiate()}.constructor_(${parameters})`;
  }
}

/** a class known when transpiling, its class constructors are checked if its chain has one */
export class StaticClassToCreate extends ClassToCreate {
  private readonly clas: string;
  private readonly check: string;

  public constructor(name: string, token: abaplint.Token, lookup: IClassNaming) {
    super();
    this.clas = lookup.lookupClassOrInterface(name, token);
    this.check = ClassConstructors.checkPrefixFor(name, this.clas, token, lookup);
  }

  public prepare(): string {
    return "";
  }

  public instantiate(): string {
    return `(${this.check}new ${this.clas}())`;
  }
}

/** a class named at runtime, CREATE OBJECT TYPE (name): looked up in abap.Classes, CX_SY_CREATE_OBJECT_ERROR if it is
 *  not found or not compatible with the static type of the target. Its class constructors run if not done yet */
export class DynamicClassToCreate extends ClassToCreate {
  private readonly id = UniqueIdentifier.get();
  private readonly internalName = UniqueIdentifier.get();

  /** name: JS code of the class name, staticName: the static type of the target, undefined if there is none to check */
  public constructor(private readonly name: string, private readonly staticName: string | undefined,
                     private readonly token: abaplint.Token, private readonly lookup: IClassNaming) {
    super();
  }

  public prepare(): string {
    const id = this.id;
    const name = this.name;
    // raised as RAISE EXCEPTION TYPE does it, with the class constructors of the exception class
    const cx = new StaticClassToCreate("CX_SY_CREATE_OBJECT_ERROR", this.token, this.lookup);
    let ret = `let ${id} = abap.Classes["${this.lookup.buildPrefix()}"+${name}.trimEnd()];\n`;
    ret += `if (${id} === undefined) { ${id} = abap.Classes[${name}.trimEnd()]; }\n`;
    ret += `if (${id} === undefined && abap.Classes['KERNEL_INTERNAL_NAME'] !== undefined) {\n`;
    ret += `  const ${this.internalName} = await abap.Classes['KERNEL_INTERNAL_NAME'].rtti_to_internal({iv_rtti: ${name}});\n`;
    ret += `  ${id} = abap.Classes[${this.internalName}.get().trimEnd()];\n`;
    ret += `}\n`;
    const cxParameters = `{classname: new abap.types.String().set(${name}.trimEnd())}`;
    ret += `if (${id} === undefined) { throw ${cx.create(cxParameters)}; }\n`;
    // ...and it has to be compatible with the STATIC type of the target.
    // A system raises CX_SY_CREATE_OBJECT_ERROR for a class that is not,
    // before the constructor runs; without this the class was assigned to
    // the reference whatever it was, and the mismatch surfaced later as a
    // javascript TypeError on the first member access - which no CATCH
    // takes, so a caller that guards its dynamic CREATE OBJECT the way the
    // documentation asks for was not guarded at all
    if (this.staticName !== undefined) {
      const staticType = this.lookup.lookupClassOrInterface(this.staticName, this.token);
      ret += `await abap.statements.checkCreateObjectType(${id}, ${staticType}, "${this.staticName.toUpperCase()}", ${name}.trimEnd());\n`;
    }
    return ret + `await abap.classConstructor(${id});\n`;
  }

  public instantiate(): string {
    return `(new ${this.id}())`;
  }
}
