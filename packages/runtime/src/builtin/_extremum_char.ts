import {Character, FieldSymbol, String} from "../types";
import {ICharacter} from "../types/_character";

type Arg = ICharacter | FieldSymbol | string | undefined;

export type CharExtremumInput = {
  val1: Arg, val2: Arg, val3?: Arg, val4?: Arg, val5?: Arg, val6?: Arg, val7?: Arg, val8?: Arg, val9?: Arg,
};

function text(input: ICharacter | FieldSymbol | string): string {
  if (typeof input === "string") {
    return input;
  }
  if (input instanceof FieldSymbol) {
    const pointer = input.getPointer() as ICharacter | undefined;
    if (pointer === undefined) {
      throw new Error("GETWA_NOT_ASSIGNED");
    }
    return text(pointer);
  }
  return input instanceof Character ? input.getTrimEnd() : input.get();
}

/** cmax( ) and cmin( ): the arguments are compared by the code of their characters */
export function charExtremum(input: CharExtremumInput, max: boolean): String {
  const values: string[] = [];
  for (const key of ["val1", "val2", "val3", "val4", "val5", "val6", "val7", "val8", "val9"] as const) {
    const arg = input[key];
    if (arg !== undefined) {
      values.push(text(arg));
    }
  }
  let ret = values[0];
  for (const value of values.slice(1)) {
    if (max ? value > ret : value < ret) {
      ret = value;
    }
  }
  return new String().set(ret);
}
