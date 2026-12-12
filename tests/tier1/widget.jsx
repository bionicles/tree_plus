export default function Widget({value}) {
    return <span>{value}</span>;
}
export const inc = n => n + 1, dec = n => n - 1;
export class Component {
    #hidden() {}
    render() { return <Widget value={0} />; }
}
