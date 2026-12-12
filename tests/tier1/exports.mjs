const send = async input => input;
const hidden = 42;
export { send as post };
export default {
    receive() { return send("ok"); }
};
