import {atSameKey, leaves} from "../control_level";
import {add} from "../operators";
import {DecFloat34, Float, Integer, Integer8, Packed} from "../types";

function isNumeric(value: any) {
  return value instanceof Integer || value instanceof Integer8 || value instanceof Packed
    || value instanceof Float || value instanceof DecFloat34;
}

/** SUM: the numeric components of the rows of the current control level, put into the work area. rows: the rows the
 *  LOOP reads, in its order; current: the row of this pass; comp: the control key of the AT block, undefined in AT FIRST,
 *  AT LAST and outside AT (then all rows are added) */
export function sum(workArea: any, rows: readonly any[], current: any, comp?: string) {
  let from = 0;
  let to = rows.length - 1;
  if (comp !== undefined && comp.trim() !== "") {
    const at = rows.indexOf(current);
    if (at >= 0) {
      from = at;
      to = at;
      while (from > 0 && atSameKey(rows[from - 1], current, comp)) {
        from--;
      }
      while (to < rows.length - 1 && atSameKey(rows[to + 1], current, comp)) {
        to++;
      }
    }
  }
  const target = leaves(workArea);
  const numeric = target.map((l, i) => isNumeric(l.value) ? i : -1).filter(i => i >= 0);
  for (const i of numeric) {
    target[i].value.clear();
  }
  for (let r = from; r <= to; r++) {
    const values = leaves(rows[r]);
    for (const i of numeric) {
      target[i].value.set(add(target[i].value, values[i].value));
    }
  }
}
