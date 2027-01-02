import {ABAPObject, Character, DataReference, Date, DecFloat, DecFloat16, DecFloat34, FieldSymbol, Float, HashedTable, Hex, HexUInt8, Integer, Integer8, Numc, Packed, String, Structure, Table, TableAccessType, Time, XString} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {ABAP} from "..";

declare const abap: ABAP;

export interface IAssignInput {
  source?: INumeric | ICharacter | Table | Structure | DataReference | FieldSymbol,
  target: FieldSymbol,
  dynamicName?: string,
  dynamicSource?: ICharacter, // first part only
  casting?: boolean,
  component?: string | ICharacter,
  // a statically specified data object, ASSIGN does not set sy-subrc then
  keepSubrc?: boolean,
  // ASSIGN source INCREMENT increment TO <fs> RANGE range.
  increment?: INumeric,
  range?: any,
  // the source is an IMPORTING parameter passed by reference, or a part of it: the kernel
  // write-protects it, and every field symbol assigned from it
  readOnly?: boolean,
  // the class the ASSIGN statement is in, INTERNAL_NAME; a READ-ONLY attribute reached through
  // a dynamic name is write-protected outside its class, its subclasses and its friends
  fromClass?: string,
}

/** the class in the hierarchy of the object that declares the attribute, undefined if none does */
function declaringClass(object: any, attribute: string): any {
  let clas = object?.constructor;
  while (clas !== undefined && clas !== null) {
    if (clas.ATTRIBUTES?.[attribute] !== undefined) {
      return clas;
    }
    clas = clas.STATIC_SUPER;
  }
  return undefined;
}

/** a READ-ONLY attribute is writable only in its class, its subclasses and its friends */
function isWriteProtectedAttribute(declaring: any, attribute: string, fromClass: string | undefined): boolean {
  if (declaring?.ATTRIBUTES?.[attribute]?.is_read_only !== "X") {
    return false;
  }
  let clas = fromClass === undefined ? undefined : abap.Classes[fromClass];
  const friends: string[] = declaring.FRIENDS || [];
  while (clas !== undefined && clas !== null) {
    if (clas === declaring
        || clas.INTERNAL_NAME === declaring.INTERNAL_NAME
        || friends.includes(clas.INTERNAL_NAME?.split("-").pop())) {
      return false;
    }
    clas = clas.STATIC_SUPER;
  }
  return true;
}

/** the interface an object reference is typed with, undefined for a reference typed with a class or OBJECT */
function staticInterface(ref: ABAPObject): {name: string, intf: any} | undefined {
  const name = ref.getQualifiedName()?.toUpperCase();
  if (name === undefined || name === "OBJECT") {
    return undefined;
  }
  // local names are short, RTTI carries the declaring program or class pool
  const scope = ref.getRTTIName()?.toUpperCase().match(/^\\(PROGRAM|CLASS-POOL)=([^\\]+)/);
  const prefix = scope ? (scope[1] === "PROGRAM" ? "PROG" : "CLAS") + "-" + scope[2] + "-" : "";
  const intf = abap.Classes[prefix + name] || abap.Classes[name];
  return intf?.INTERNAL_TYPE === "INTF" ? {name, intf} : undefined;
}

/** the interface and the interfaces it includes, transitively */
function includedInterfaces(intf: any, name: string, found = new Set<string>()): Set<string> {
  if (found.has(name)) {
    return found;
  }
  found.add(name);
  const internalName: string = intf?.INTERNAL_NAME || "";
  const prefix = internalName.substring(0, internalName.lastIndexOf("-") + 1);
  for (const i of (intf?.IMPLEMENTED_INTERFACES || []) as string[]) {
    includedInterfaces(abap.Classes[prefix + i] || abap.Classes[i], i.toUpperCase(), found);
  }
  return found;
}

/** A dynamic name through a reference typed with an interface reaches the components of that
 *  interface only, not the other components of the object's class: ATTR is the interface's
 *  INTF~ATTR, an attribute or an alias of its own, and INTF~ATTR names the interface or one it
 *  includes. Through a class or OBJECT reference the dynamic type counts, so nothing changes there.
 *  Returns the component to look up, undefined when the interface has no such component */
function interfaceComponent(ref: ABAPObject, component: string): string | undefined {
  const typed = staticInterface(ref);
  if (typed === undefined) {
    return component;
  }
  const tilde = component.indexOf("~");
  if (tilde < 0) {
    return typed.name + "~" + component;
  }
  const owner = component.substring(0, tilde).toUpperCase();
  return includedInterfaces(typed.intf, typed.name).has(owner) ? component : undefined;
}

interface ILayoutEntry {
  node: any,
  offset: number,
  size: number,
}

/** size and alignment in bytes of a data object, as a unicode system lays it out;
 *  deep components (strings, tables, references) are a reference of 8 bytes */
function sizeOf(node: any): {size: number, align: number} {
  if (node instanceof Structure) {
    let size = 0;
    let align = 1;
    for (const c of structureComponents(node)) {
      const s = sizeOf(c);
      size = Math.ceil(size / s.align) * s.align + s.size;
      align = Math.max(align, s.align);
    }
    return {size: Math.ceil(size / align) * align, align};
  } else if (node instanceof Character || node instanceof Numc) {
    return {size: node.getLength() * 2, align: 2};
  } else if (node instanceof Date) {
    return {size: 16, align: 2};
  } else if (node instanceof Time) {
    return {size: 12, align: 2};
  } else if (node instanceof Hex || node instanceof HexUInt8 || node instanceof Packed) {
    return {size: node.getLength(), align: 1};
  } else if (node instanceof Integer) {
    return {size: 4, align: 4};
  } else if (node instanceof DecFloat34) {
    return {size: 16, align: 8};
  }
  // int8, f, utclong, and the deep types
  return {size: 8, align: 8};
}

/** the components of a structure in order, a component of an INCLUDE ... AS group only once */
function structureComponents(node: Structure): any[] {
  const seen = new Set<any>();
  const ret: any[] = [];
  for (const c of Object.values(node.get())) {
    if (!seen.has(c)) {
      seen.add(c);
      ret.push(c);
    }
  }
  return ret;
}

/** every data object in the range with its byte offset, nested structures and their components */
function layout(node: any, offset: number, ret: ILayoutEntry[]): void {
  const size = sizeOf(node).size;
  ret.push({node, offset, size});
  if (node instanceof Structure) {
    let current = 0;
    for (const c of structureComponents(node)) {
      const s = sizeOf(c);
      current = Math.ceil(current / s.align) * s.align;
      layout(c, offset + current, ret);
      current += s.size;
    }
  }
}

/** ASSIGN dobj INCREMENT inc TO <fs> [RANGE range]: the memory area starts inc times the length
 *  of dobj after dobj, has the length and the type of dobj, and must lie within range, which is
 *  dobj itself without RANGE. Outside of it sy-subrc is 4 and the field symbol is kept */
function assignIncrement(input: IAssignInput): void {
  const dobj = input.source instanceof FieldSymbol ? input.source.getPointer() : input.source;
  if (dobj === undefined) {
    throw new Error("GETWA_NOT_ASSIGNED");
  }
  let range = input.range instanceof FieldSymbol ? input.range.getPointer() : input.range;
  if (range === undefined) {
    range = dobj;
  }

  const entries: ILayoutEntry[] = [];
  layout(range, 0, entries);
  const self = entries.find(e => e.node === dobj);
  if (self === undefined) {
    throw new Error("ASSIGN INCREMENT: data object is not within the RANGE");
  }

  const start = self.offset + input.increment!.get() * self.size;
  if (start < 0 || start + self.size > entries[0].size) {
    abap.builtin.sy.get().subrc.set(4);
    return;
  }

  const targetType = input.target.getType();
  if (input.casting !== true
      && targetType !== undefined
      && EXPLICIT_ELEMENTARY.includes(targetType.constructor)
      && targetType.constructor !== dobj.constructor) {
    throw new Error("ASSIGN_TYPE_CONFLICT");
  }

  const area = entries.find(e => e.offset === start
    && e.size === self.size
    && e.node.constructor === dobj.constructor);
  if (area === undefined) {
    throw new Error("ASSIGN INCREMENT: memory area is not a component of the same type, not supported");
  }

  if (input.casting) {
    input.target.setCasting();
  }
  input.target.assign(area.node, input.source instanceof FieldSymbol && input.source.isReadOnly());
  abap.builtin.sy.get().subrc.set(0);
}

/** the kind of a table a field symbol is declared with, or a table holds: undefined
 *  when the runtime does not know it */
function tableKind(t: any): TableAccessType | undefined {
  if (t instanceof HashedTable) {
    return TableAccessType.hashed;
  } else if (t instanceof Table) {
    return t.getOptions()?.primaryKey?.type;
  }
  return undefined;
}

// elementary types no generic type (any, data, clike, csequence, simple, numeric, c, n, x, p)
// is transpiled to, so a field symbol of one of them is declared with that type
const EXPLICIT_ELEMENTARY: readonly unknown[] = [Integer, Integer8, String, XString, Float, DecFloat16, DecFloat34, Date, Time];

/** a system refuses an ASSIGN whose target field symbol is declared with a type the source
 *  does not have: a table of another kind is ASSIGN_TYPE_CONFLICT, an elementary type of
 *  another kind is ASSIGN_TYPE_CONFLICT too unless CASTING is given, both uncatchable */
function checkTypeConflict(target: FieldSymbol, source: any, casting: boolean | undefined): void {
  const targetType = target.getType();
  if (targetType === undefined || source === null || typeof source !== "object") {
    return;
  }

  if (targetType instanceof DecFloat && casting !== true) {
    // DecFloat16 extends DecFloat34.
    if (!(source instanceof DecFloat34)) {
      throw new Error("ASSIGN_TYPE_CONFLICT");
    }
    return;
  }

  const targetKind = tableKind(targetType);
  if (targetKind !== undefined) {
    const sourceKind = tableKind(source);
    if (sourceKind === undefined
        || sourceKind === TableAccessType.index
        || sourceKind === TableAccessType.any) {
      // a source table the runtime cannot place is accepted, as before
      return;
    }
    const conflict = targetKind === TableAccessType.index ? sourceKind === TableAccessType.hashed
      : targetKind === TableAccessType.any ? false
      : sourceKind !== targetKind;
    if (conflict) {
      throw new Error("ASSIGN_TYPE_CONFLICT");
    }
    return;
  }

  if (casting === true
      || EXPLICIT_ELEMENTARY.includes(targetType.constructor) === false
      || source.constructor === targetType.constructor) {
    return;
  }
  if (source instanceof Table || source instanceof HashedTable || source instanceof Structure
      || source instanceof DataReference || source instanceof ABAPObject || source instanceof FieldSymbol) {
    // abaplint types a FIELD-SYMBOLS TYPE STANDARD TABLE OF i by its row type: only an
    // elementary source is compared
    return;
  }
  throw new Error("ASSIGN_TYPE_CONFLICT");
}

export function assign(input: IAssignInput) {
//  console.dir(input);

  if (input.increment !== undefined) {
    assignIncrement(input);
    return;
  }

/*
  if (input.source instanceof FieldSymbol) {
    return assign({...input, source: input.source.getPointer()});
  }
*/

  if (input.dynamicName) {
    // a write-protected field symbol, followed by components only, keeps the protection
    let readOnly = false;
    if (input.dynamicSource instanceof FieldSymbol) {
      readOnly = input.dynamicSource.isReadOnly();
      input.dynamicSource = input.dynamicSource.getPointer();
    }

    input.dynamicName = input.dynamicName.trimEnd();
    if (readOnly && (input.dynamicName.includes("->") || input.dynamicName.includes("=>"))) {
      readOnly = false;
    }

    // a READ-ONLY attribute reached from outside its class, see isWriteProtectedAttribute
    let attributeReadOnly = false;
    if (input.dynamicName.includes("->")) {
      if (input.dynamicSource instanceof ABAPObject || input.dynamicSource instanceof DataReference) {
        const split = input.dynamicName.split(/->|-/);
        split.shift();
        for (const s of split) {
          const upperS = s.toUpperCase().trimEnd();
          if (upperS === "*") {
            if (!(input.dynamicSource instanceof DataReference)
                && !(input.dynamicSource instanceof FieldSymbol)) {
              // an earlier segment resolved to nothing, or to something that has
              // no address, so the name cannot be followed: sy-subrc 4
              abap.builtin.sy.get().subrc.set(4);
              return;
            }
            // the data a reference points to is not the attribute
            attributeReadOnly = false;
            // @ts-ignore
            input.dynamicSource = input.dynamicSource.dereference();
            if (input.dynamicSource instanceof FieldSymbol) {
              // a write-protected reference hands out a field symbol, the name goes on with the data object
              input.dynamicSource = input.dynamicSource.getPointer();
            }
          } else if (upperS === "TABLE_LINE" && input.dynamicSource instanceof DataReference) {
            // @ts-ignore
            input.dynamicSource = input.dynamicSource.getPointer();
            if (input.dynamicSource instanceof Table || input.dynamicSource instanceof HashedTable) {
              const options = input.dynamicSource.getOptions();
              if (options?.withHeader === true) {
                // @ts-ignore
                input.dynamicSource = input.dynamicSource.getHeader();
              } else {
                input.dynamicSource = undefined;
              }
            }
          } else {
            let sourceContainer: any = input.dynamicSource;
            if (sourceContainer instanceof DataReference) {
              sourceContainer = sourceContainer.getPointer();
            }
            if (sourceContainer instanceof Table || sourceContainer instanceof HashedTable) {
              if (sourceContainer.getOptions()?.withHeader === true) {
                sourceContainer = sourceContainer.getHeader();
              } else {
                abap.builtin.sy.get().subrc.set(4);
                return;
              }
            }
            const source = sourceContainer?.get();
            if (source === undefined) {
              abap.builtin.sy.get().subrc.set(4);
              return;
            }
            const component = sourceContainer instanceof ABAPObject
              ? interfaceComponent(sourceContainer, s.trimEnd())
              : s;
            if (component === undefined) {
              abap.builtin.sy.get().subrc.set(4);
              return;
            }
            const componentName = sourceContainer instanceof Structure
              ? component.toLowerCase()
              : component.toLowerCase().replace(/[~\\/]/g, "$");
            let next = source[componentName as any];
            if (next === undefined && source.FRIENDS_ACCESS_INSTANCE !== undefined) {
              // it might be private, note this currently does not respect encapsulation properly
              next = source.FRIENDS_ACCESS_INSTANCE[componentName];
            }
            if (sourceContainer instanceof ABAPObject) {
              const attribute = component.toUpperCase();
              attributeReadOnly = isWriteProtectedAttribute(declaringClass(source, attribute), attribute, input.fromClass);
            }
            // @ts-ignore
            input.dynamicSource = next;
          }
        }
      } else {
        abap.builtin.sy.get().subrc.set(4);
        return;
      }
    } else if (input.dynamicName.includes("=>")) {
      const split = input.dynamicName.split("=>");

      const clas = abap.Classes[split[0].toUpperCase()];
      if (clas === undefined) {
        abap.builtin.sy.get().subrc.set(4);
        return;
      }

      const attribute = split[1].toLowerCase();
      const qualified = split[0].toLowerCase() + "$" + attribute;
      input.dynamicSource = clas[attribute] ?? clas[qualified];
    }

    if (input.dynamicSource) {
      checkTypeConflict(input.target, input.dynamicSource, input.casting);
      input.target.assign(input.dynamicSource, readOnly || attributeReadOnly);
      abap.builtin.sy.get().subrc.set(0);
    } else {
      abap.builtin.sy.get().subrc.set(4);
    }
  } else if (input.component) {
    if (input.source instanceof FieldSymbol) {
      // a component of a write-protected field symbol is write-protected
      input.readOnly = input.readOnly === true || input.source.isReadOnly();
      input.source = input.source.getPointer() as any;
      assign(input);
      return;
    } else if (input.source instanceof DataReference) {
      input.readOnly = input.readOnly === true || input.source.pointsToReadOnly();
      input.source = input.source.getPointer() as any;
      assign(input);
      return;
    } else if (!(input.source instanceof Structure)
        && !(input.source instanceof Table)) {
      abap.builtin.sy.get().subrc.set(4);
      return;
    }

    let component = input.component;
    if (typeof component !== "string") {
      component = component.get();
    }
    if (input.source instanceof Table) {
      if (input.source.getOptions()?.withHeader === true) {
        input.source = input.source.getHeader();
      } else {
        // result is the table itself, no change of input.source
      }
    }

    let result: any = undefined;
    if (typeof component === "number") {
      if (component === 0) {
        result = input.source;
      } else if (input.source instanceof Structure) {
        const structure_as_object = input.source.get();
        const keys = Object.keys(structure_as_object);
        const component_name = keys[component - 1];
        result = structure_as_object[component_name];
      }
    } else if (!(input.source instanceof Table)){
      // the whole name first: a structure built at runtime may carry a
      // component whose NAME has a dash (RAP's %element-<field>); then the
      // dash as a path, where a missing step is sy-subrc 4
      const name = component.toLowerCase().trimEnd();
      const source: any = input.source;
      result = source.get()[name];
      if (result === undefined && name.includes("-")) {
        result = source;
        for (const s of name.split("-")) {
          result = result?.get()[s];
        }
      }
    }

    if (result === undefined) {
      // not a field in the structure
      abap.builtin.sy.get().subrc.set(4);
    } else {
      checkTypeConflict(input.target, result, input.casting);
      input.target.assign(result, input.readOnly);
      abap.builtin.sy.get().subrc.set(0);
    }

  } else {
//    console.dir(input);
    if (input.source instanceof FieldSymbol) {
      const pnt = input.source.getPointer();
      if (pnt === undefined) {
        throw new Error("GETWA_NOT_ASSIGNED");
      }
      checkTypeConflict(input.target, pnt, input.casting);
      input.target.assign(pnt, input.readOnly === true || input.source.isReadOnly());
      abap.builtin.sy.get().subrc.set(0);
    } else if (input.source === undefined) {
      abap.builtin.sy.get().subrc.set(4);
    } else {
      if (input.source instanceof Table && input.source.getOptions()?.withHeader === true) {
        input.target.assign(input.source.getHeader(), input.readOnly);
      } else if ((input.target.getType() instanceof Table || input.target.getType() instanceof HashedTable)
          && !(input.source instanceof Table)
          && !(input.source instanceof HashedTable)) {
        throw new Error("ASSIGN_TYPE_CONFLICT");
      } else {
        checkTypeConflict(input.target, input.source, input.casting);
        if (input.casting) {
          input.target.setCasting();
        }
        input.target.assign(input.source, input.readOnly);
      }
      if (input.keepSubrc !== true) {
        abap.builtin.sy.get().subrc.set(0);
      }
    }

  }

}