/// Type documentation.
export interface Visitor {
    value: number
    visit(): void
}
export abstract class Abstract {
    protected abstract load(): void
}
export class Public {
    private value = 0
    protected count = 2
    #hidden() {}
    run(): void {}
}
export enum Size { Small, Large = 10 }
export type Count = number
export namespace Module { export function run() {} }
export function *items() { yield 1 }
export function overload(value: string): number
export function overload(value: string) { return value.length }
export const callback = (value: number) => value * 2
const first = 1, second = 2
