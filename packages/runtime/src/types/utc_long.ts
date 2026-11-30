import {Hex} from "./hex";
import {ICharacter} from "./_character";
import {INumeric} from "./_numeric";

export class UTCLong implements ICharacter {
  private value: string;
  private readonly qualifiedName: string | undefined;
  /** short text of a DDIC table field typed with a built-in type, DD03P-DDTEXT */
  private readonly description: string | undefined;

  public constructor(input?: {qualifiedName?: string, description?: string}) {
    this.clear();
    this.qualifiedName = input?.qualifiedName;
    this.description = input?.description;
  }

  public clone(): UTCLong {
    const n = new UTCLong({qualifiedName: this.qualifiedName, description: this.description});
    n.value = this.value;
    return n;
  }

  public getQualifiedName() {
    return this.qualifiedName;
  }

  public getDescription() {
    return this.description;
  }

  public getOffset(_input: { offset?: number | undefined; length?: number | undefined; }): ICharacter {
    throw new Error("Method not implemented, getOffset(), utcLong");
  }

public set(value: INumeric | ICharacter | Hex | string | number) {
  if (typeof value === "string") {
    this.value = value;
  } else if (typeof value === "number") {
    this.value = value + "";
  } else {
    this.set(value.get());
  }
  return this;
}

  public clear(): void {
    this.value = "";
  }

  public get(): string {
    return this.value;
  }

}