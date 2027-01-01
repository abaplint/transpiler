import * as abaplint from "@abaplint/core";

/** what ClassConstructors and StaticAttributeAccess need to know about the classes of the code being transpiled,
 *  implemented by Traversal */
export interface IClassLookup {
  readonly reg: abaplint.IRegistry;
  findCurrentScopeByToken(token: abaplint.Token): abaplint.ISpaghettiScopeNode | undefined;
  findClassDefinition(name: string | undefined, scope: abaplint.ISpaghettiScopeNode | undefined): abaplint.IClassDefinition | undefined;
  /** the name of the class in abap.Classes */
  buildInternalName(name: string, def: abaplint.IClassDefinition | abaplint.IInterfaceDefinition | undefined): string;
}

/** also names classes in the generated code, for creating objects, see object_creation.ts */
export interface IClassNaming extends IClassLookup {
  lookupClassOrInterface(name: string | undefined, token: abaplint.Token | undefined, directGlobal?: boolean): string;
  /** the prefix of the names of the local classes of the current object in abap.Classes */
  buildPrefix(): string;
}
