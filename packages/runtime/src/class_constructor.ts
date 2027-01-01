/** Runs the class constructors of a class at its first use, as a system does: the class constructors
 *  of the super classes first, then the class's own, each once. A class with its own class constructor
 *  has a static INTERNAL_CCTOR_DONE field, false until it runs; a class without one reads the field of
 *  its super class through the prototype chain, which has the same meaning for it.
 *  The flag is set before the class constructor runs, so it can use its own class.
 *  No exception can leave a class constructor: one that does not end normally is a runtime error, which no CATCH
 *  handles. cls is the JavaScript class, undefined or classes without class constructors do nothing */
export async function classConstructor(cls: any): Promise<void> {
  if (typeof cls !== "function") {
    return;
  }
  const parent = Object.getPrototypeOf(cls);
  if (typeof parent === "function" && parent.INTERNAL_CCTOR_DONE === false) {
    await classConstructor(parent);
  }
  if (Object.prototype.hasOwnProperty.call(cls, "INTERNAL_CCTOR_DONE") && cls.INTERNAL_CCTOR_DONE === false) {
    cls.INTERNAL_CCTOR_DONE = true;
    try {
      await cls.class_constructor();
    } catch (error) {
      throw new Error(`Runtime error, the class constructor of ${cls.INTERNAL_NAME ?? cls.name} did not end normally`, {cause: error});
    }
  }
}

/** The class declaring a static attribute accessed by a dynamic name, as ASSIGN does, which can be a super class
 *  of the one named: accessing the attribute runs its class constructors. name is "CLASS=>ATTRIBUTE", or
 *  "=>ATTRIBUTE" with cls the JS class when the class is known when transpiling, ASSIGN class=>(name).
 *  classes: abap.Classes, where a class named at runtime is looked up. Synchronous, as most dynamic ASSIGNs
 *  name no static attribute: undefined for those, for a constant or a class not found */
export function staticAttributeClass(classes: {[name: string]: any}, name: string, cls?: any): any {
  const arrow = name.indexOf("=>");
  if (arrow < 0) {
    return undefined;
  }
  const attribute = name.substring(arrow + 2).trimEnd().toUpperCase();
  for (cls = cls ?? classes[name.substring(0, arrow).trimEnd().toUpperCase()]; typeof cls === "function"; cls = Object.getPrototypeOf(cls)) {
    const meta = Object.prototype.hasOwnProperty.call(cls, "ATTRIBUTES") ? cls.ATTRIBUTES?.[attribute] : undefined;
    if (meta !== undefined) {
      return meta.is_constant === "X" ? undefined : cls;
    }
  }
  return undefined;
}
