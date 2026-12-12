const ignored = "function fake() {}";
exports.load = async (name) => {
    function normalize(s) { return s.trim(); }
    return normalize(name);
};
module.exports.run = function run() {};
