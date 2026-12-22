#ifndef SEMANTIC_H
#define SEMANTIC_H

#include <map>
#include <string>
#include <vector>
#include "syntax_tree.h"

struct SemanticError {
    std::size_t pos;
    std::string message;
};

struct SemanticAnalyzer {
    using string = std::string;
    using size_t = std::size_t;
    using Children = std::vector<size_t>;

    struct Variable {
        string type;
        string size;
    };

    struct Function {
        string result;
        std::vector<string> parameters;
    };

    const std::vector<SyntaxTree::Node>& nodes;
    const std::vector<Token>& tokens;
    std::map<string, Function> functions;
    std::vector<std::map<string, Variable>> scopes;
    std::map<string, size_t> labels;
    std::vector<size_t> jumps, loops;
    std::vector<string> types;
    std::vector<size_t> next;
    std::vector<bool> visited;
    string resultType;

    SemanticAnalyzer(const SyntaxTree& tree, const std::vector<Token>& tokens)
        : nodes(tree.nodes), tokens(tokens), scopes(1), types(nodes.size()),
          next(nodes.size()), visited(nodes.size()) {}

    const Token& token(size_t node) const {
        return tokens[nodes[node].token];
    }

    const string& value(size_t node) const {
        return token(node).value;
    }

    string rule(size_t node) const {
        return nodes[node].rule ? nodes[node].rule : "";
    }

    [[noreturn]] void error(size_t node, const string& message) const {
        throw SemanticError{nodes[node].token, message};
    }

    void collectFunctions() {
        for (size_t node : nodes[0].children) {
            if (rule(node) != "Функция") continue;
            const auto& functionChildren = nodes[node].children;
            const string& functionName = value(functionChildren[2]);
            if (functions.count(functionName)) error(functionChildren[2], "Функция «" + functionName + "» уже объявлена.");
            Function& signature = functions[functionName];
            signature.result = value(functionChildren[1]);
            for (size_t child : functionChildren) {
                if (rule(child) == "Параметр") signature.parameters.push_back(value(child));
            }
        }
    }

    void declare(size_t id, const string& type, const string& size = "") {
        const string& name = value(id);
        if (scopes.back().count(name) || (scopes.size() == 1 && functions.count(name))) {
            error(id, "Имя «" + name + "» уже объявлено в этой области.");
        }
        scopes.back()[name] = {type, size};
    }

    const Variable* findVariable(const string& name) const {
        for (auto scope = scopes.rbegin(); scope != scopes.rend(); scope++) {
            auto it = scope->find(name);
            if (it != scope->end()) return &it->second;
        }
        return nullptr;
    }

    const Variable& variable(size_t id) const {
        const string& name = value(id);
        const Variable* found = findVariable(name);
        if (found) return *found;
        if (functions.count(name)) error(id, "Для вызова функции «" + name + "» нужны скобки.");
        error(id, "Переменная «" + name + "» не объявлена.");
    }

    string typeOf(size_t node) const {
        if (nodes[node].rule) return types[node];
        const string& kind = token(node).type;
        if (kind == "int_lit") return "int";
        if (kind == "float_lit") return "double";
        if (kind == "bool_lit") return "bool";
        if (kind == "char_lit") return "char";
        if (kind == "str_lit") return "string";
        const Variable& var = variable(node);
        if (!var.size.empty()) error(node, "Для массива «" + value(node) + "» нужен индекс.");
        return var.type;
    }

    bool number(const string& type) const {
        return type == "int" || type == "double";
    }

    void requireType(size_t node, const string& expected) const {
        string actual = typeOf(node);
        if (actual == expected || (expected == "double" && actual == "int")) return;
        error(node, "Ожидается тип " + expected + ", получен " + actual + ".");
    }

    string unary(const Children& children) const {
        const string& op = value(children[0]);
        if (op == "!") {
            requireType(children[1], "bool");
            return "bool";
        }
        string type = typeOf(children[1]);
        if (!number(type)) error(children[0], "Унарный «" + op + "» требует число.");
        return type;
    }

    string binary(const Children& children) const {
        const string& op = value(children[1]);
        string left = typeOf(children[0]);
        string right = typeOf(children[2]);
        if (op == ",") return right;
        bool numeric = number(left) && number(right);
        bool same = left == right && left != "void";
        if (op == "&&" || op == "||") {
            if (left == "bool" && right == "bool") return "bool";
        } else if (op == "==" || op == "!=") {
            if (same || numeric) return "bool";
        } else if (op == "<" || op == ">" || op == "<=" || op == ">=") {
            if (numeric || (same && (left == "char" || left == "string"))) return "bool";
        } else if (op == "%") {
            if (left == "int" && right == "int") return "int";
        } else if (op == "+" && left == "string" && right == "string") {
            return "string";
        } else if (numeric) {
            return left == "double" || right == "double" ? "double" : "int";
        }
        error(children[1], "Оператор «" + op + "» неприменим к " + left + " и " + right + ".");
    }

    string call(const Children& children) const {
        size_t id = children[0];
        const string& name = value(id);
        if (nodes[id].rule || findVariable(name)) error(id, "Вызвать можно только функцию.");
        auto it = functions.find(name);
        if (it == functions.end()) error(id, "Функция «" + name + "» не объявлена.");
        const Function& function = it->second;
        size_t count = 0;
        for (size_t i = 2; i + 1 < children.size(); i += 2) count++;
        if (count != function.parameters.size()) {
            error(id, "Функция «" + name + "» ожидает аргументов: " +
                  std::to_string(function.parameters.size()) + ", получено: " + std::to_string(count) + ".");
        }
        for (size_t i = 0; i < count; i++) {
            requireType(children[2 + i * 2], function.parameters[i]);
        }
        return function.result;
    }

    string digits(size_t node) const {
        const string& text = value(node);
        size_t first = text.find_first_not_of('0');
        return first == string::npos ? "0" : text.substr(first);
    }

    string index(size_t id, size_t subscript) const {
        if (nodes[id].rule) error(id, "Индекс допустим только у одномерного массива.");
        const Variable& var = variable(id);
        if (var.size.empty()) error(id, "Переменная «" + value(id) + "» не является массивом.");
        requireType(subscript, "int");
        bool negative = false;
        while (nodes[subscript].rule) {
            string kind = rule(subscript);
            const auto& children = nodes[subscript].children;
            if (kind == "Выражение") subscript = children[0];
            else if (kind == "Группа") subscript = children[1];
            else if (kind == "Унарная операция") {
                if (value(children[0]) == "-") negative = !negative;
                subscript = children[1];
            } else break;
        }
        if (!nodes[subscript].rule && token(subscript).type == "int_lit") {
            string position = digits(subscript);
            if ((negative && position != "0") || position.size() > var.size.size() ||
                (position.size() == var.size.size() && position >= var.size)) {
                error(subscript, "Индекс выходит за границы массива «" + value(id) + "».");
            }
        }
        return var.type;
    }

    void declaration(const Children& children) {
        const string& type = value(children[0]);
        string size;
        if (value(children[2]) == "[") {
            size = digits(children[3]);
            if (size == "0") error(children[3], "Размер массива должен быть больше нуля.");
        }
        size_t count = 0;
        for (size_t child : children) {
            if (rule(child) != "Выражение") continue;
            if (!size.empty() && std::to_string(count) == size) {
                error(child, "Слишком много значений для массива «" + value(children[1]) + "».");
            }
            requireType(child, type);
            count++;
        }
        declare(children[1], type, size);
    }

    void read(const Children& children) const {
        size_t i = 2;
        while (i < children.size() - 2) {
            if (value(children[i + 1]) == "[") {
                index(children[i], children[i + 2]);
                i += 5;
            } else {
                typeOf(children[i]);
                i += 2;
            }
        }
    }

    size_t forCondition(size_t header) const {
        const auto& children = nodes[header].children;
        size_t i = rule(children[1]) == "Объявление" || value(children[1]) == ";" ? 2 : 3;
        return value(children[i]) == ";" ? 0 : children[i];
    }

    void checkReturn(size_t node) const {
        const auto& children = nodes[node].children;
        if (resultType == "void") {
            if (children.size() > 2) error(node, "Функция void не возвращает значение.");
        } else {
            if (children.size() == 2) error(node, "Нужно вернуть значение типа " + resultType + ".");
            requireType(children[1], resultType);
        }
    }

    void enter(size_t node) {
        string kind = rule(node);
        const auto& children = nodes[node].children;
        if (kind == "Функция") {
            resultType = value(children[1]);
            labels.clear();
            jumps.clear();
            scopes.emplace_back();
        } else if (kind == "Блок") {
            if (rule(nodes[node].parent) != "Функция") scopes.emplace_back();
            for (size_t i = 1; i + 1 < children.size(); i++) {
                next[children[i]] = i + 2 == children.size() ? next[node] : children[i + 1];
            }
        } else if (kind == "if") {
            next[children[2]] = next[node];
            if (children.size() == 5) next[children[4]] = next[node];
        } else if (kind == "for" || kind == "while" || kind == "do") {
            if (kind == "for") scopes.emplace_back();
            loops.push_back(node);
            if (kind == "do") next[children[1]] = children[3];
            else next[children[2]] = node;
        } else if (kind == "break" || kind == "continue") {
            if (loops.empty()) error(node, "«" + kind + "» допустим только внутри цикла.");
            size_t loop = loops.back();
            if (kind == "break") next[node] = next[loop];
            else next[node] = rule(loop) == "do" ? nodes[loop].children[3] : loop;
        } else if (kind == "Метка") {
            const string& name = value(node);
            if (labels.count(name)) error(node, "Метка «" + name + "» уже объявлена.");
            labels[name] = nodes[node].parent;
        } else if (kind == "goto") {
            jumps.push_back(node);
        }
    }

    void leave(size_t node) {
        string kind = rule(node);
        const auto& children = nodes[node].children;
        if (kind == "Выражение") types[node] = typeOf(children[0]);
        else if (kind == "Группа") types[node] = typeOf(children[1]);
        else if (kind == "Бинарная операция") types[node] = binary(children);
        else if (kind == "Унарная операция") types[node] = unary(children);
        else if (kind == "Вызов") types[node] = call(children);
        else if (kind == "Индекс") types[node] = index(children[0], children[2]);
        else if (kind == "Объявление") declaration(children);
        else if (kind == "Параметр") declare(children[1], value(children[0]));
        else if (kind == "Присваивание") requireType(children[2], typeOf(children[0]));
        else if (kind == "Условие") requireType(children[1], "bool");
        else if (kind == "Заголовок цикла") {
            size_t condition = forCondition(node);
            if (condition) requireType(condition, "bool");
        } else if (kind == "read") {
            read(children);
        } else if (kind == "print") {
            for (size_t child : children) {
                if (rule(child) == "Выражение" && typeOf(child) == "void") {
                    error(child, "Нельзя вывести результат функции void.");
                }
            }
        } else if (kind == "return") {
            checkReturn(node);
        } else if (kind == "Блок") {
            scopes.pop_back();
        } else if (kind == "for" || kind == "while" || kind == "do") {
            loops.pop_back();
            if (kind == "for") scopes.pop_back();
        } else if (kind == "Функция") {
            finishFunction(node);
        }
    }

    void addBranches(std::vector<size_t>& pending, size_t condition, size_t yes, size_t no) const {
        if (!condition) {
            pending.push_back(yes);
            return;
        }
        size_t test = nodes[condition].children[0];
        while (rule(test) == "Группа") test = nodes[test].children[1];
        if (!nodes[test].rule && token(test).type == "bool_lit") {
            pending.push_back(value(test) == "true" ? yes : no);
        } else {
            pending.push_back(yes);
            pending.push_back(no);
        }
    }

    void finishFunction(size_t function) {
        for (size_t jump : jumps) {
            size_t id = nodes[jump].children[1];
            auto it = labels.find(value(id));
            if (it == labels.end()) error(id, "Метка «" + value(id) + "» не найдена.");
            next[jump] = it->second;
        }
        if (resultType == "void") {
            return;
        }
        size_t body = nodes[function].children.back();
        std::vector<size_t> pending = {body};
        while (!pending.empty()) {
            size_t node = pending.back();
            pending.pop_back();
            if (!node) {
                error(nodes[body].children.back(), "Функция может завершиться без return.");
            }
            if (visited[node]) {
                continue;
            }
            visited[node] = true;
            const auto& children = nodes[node].children;
            string kind = rule(node);
            if (kind == "return") {
                continue;
            }
            if ((kind == "Блок" && children.size() > 2) || kind == "do") {
                pending.push_back(children[1]);
            } else if (kind == "Условие") {
                size_t loop = nodes[node].parent;
                addBranches(pending, children[1], nodes[loop].children[1], next[loop]);
            } else if (kind == "for") {
                addBranches(pending, forCondition(children[1]), children[2], next[node]);
            } else if (kind == "if" || kind == "while") {
                size_t condition = nodes[children[1]].children[1];
                size_t otherwise = children.size() == 5 ? children[4] : next[node];
                addBranches(pending, condition, children[2], otherwise);
            } else {
                pending.push_back(next[node]);
            }
        }
    }

    void check() {
        collectFunctions();
        struct Step {
            size_t node;
            bool done;
        };
        std::vector<Step> stack = {{0, false}};
        while (!stack.empty()) {
            Step step = stack.back();
            stack.pop_back();
            if (step.done) {
                leave(step.node);
            } else {
                enter(step.node);
                stack.push_back({step.node, true});
                const auto& children = nodes[step.node].children;
                for (auto it = children.rbegin(); it != children.rend(); it++) {
                    if (nodes[*it].rule) {
                        stack.push_back({*it, false});
                    }
                }
            }
        }
    }
};

#endif
