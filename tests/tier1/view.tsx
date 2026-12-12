type Props = { title: string };
export const View = ({title}: Props) => (
    <h1>{title}</h1>
);
export class User {
    #id = 12;
    private hidden() {}
    @log
    async display(title: string): Promise<void> {}
    handler = (n: number) => n + 1;
}
export const Card = memo((props: Props) => <View {...props} />);
export enum Mode { Read, Write = 3 }
