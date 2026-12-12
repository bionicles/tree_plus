export interface Store<T> {
    readonly value: T;
    get(key: string): T;
}
export declare function parse(input: string): Store<string>;
export declare function parse(input: number): Store<number>;
export type Id = string | number;
declare const internal: boolean;
