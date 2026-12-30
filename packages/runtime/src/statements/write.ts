import {Context} from "../context";
import {Float, Packed, String, Structure} from "../types";
import {FieldSymbol} from "../types/field_symbol";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";

export interface IWriteOptions {
  newLine?: boolean,
  skipLine?: boolean,
  target?: ICharacter,
  currency?: ICharacter,
  exponent?: ICharacter | INumeric,
  // suppresses the thousands separators
  noGrouping?: boolean,
  noSign?: boolean,
}

const NO_DEICMAL_CURRENCIES = ["HUF", "KRW", "JPY"];

export class WriteStatement {
  private readonly context: Context;

  public constructor(context: Context) {
    this.context = context;
  }

  public write(source: INumeric | ICharacter | FieldSymbol | string | number | undefined, options?: IWriteOptions) {
    let right = false;

    if (source === undefined) {
      throw new Error("WriteStatement: source is undefined");
    }

    if (this.context.newLinePending === true) {
      this.context.newLinePending = false;
      if (options?.newLine !== true && options?.skipLine !== true && this.context.console.isEmpty() === false
          && this.context.console.get().endsWith("\n") === false) {
        this.context.console.add("\n");
      }
    }

    if (options?.skipLine === true) {
      this.context.console.add("\n");
    } else {
      if (options?.newLine === true && this.context.console.isEmpty() === false) {
        this.context.console.add("\n");
      }

      let result = "";
      if (typeof source === "string" || typeof source === "number") {
        result = source.toString();
      } else if (source instanceof Structure) {
        const obj = source.getCharacter();
        this.write(obj, {...options});
      } else if (source instanceof Float || (source instanceof FieldSymbol && source.getPointer() instanceof Float)) {
        // a float behind a field symbol is formatted the same way
        const float: Float = source instanceof FieldSymbol ? source.getPointer() : source;
        if (options?.exponent?.get() === 0) {
          const tens = float.getRaw().toFixed(0).length - 1;
          if (options.noSign === true  && float.getRaw() < 0) {
            result = float.getRaw().toFixed(17 - tens).replace(".", ",");
            result = result.replace("-", "");
          } else {
            result = float.getRaw().toFixed(16 - tens).replace(".", ",");
          }
        } else {
          result = float.get().toString();
        }
      } else if (source instanceof Packed) {
        if (NO_DEICMAL_CURRENCIES.includes(options?.currency?.get().trimEnd() || "")) {
// todo: more work needed here,
          result = (source.get() * 100).toFixed(0).replace(".", ",");
        } else {
          result = source.toFixed(source.getDecimals()).replace(".", ",");
        }
        right = true;
      } else if (source instanceof String || (source instanceof FieldSymbol && source.getPointer() instanceof String)) {
        // an enumerated value is written as the name of its constant
        const text: String = source instanceof FieldSymbol ? source.getPointer() : source;
        result = text.getText();
      } else {
        result = source.get().toString();
      }

      if (options?.noSign === true) {
        result = result.replace("-", "");
      }

      if (options?.target) {
        if (right === true) {
          const len = options.target.get().length;
          options.target.set(" ".repeat(len - result.length) + result);
        } else {
          options.target.set(result);
        }
      } else {
        this.context.console.add(result);
      }

    }
  }
}