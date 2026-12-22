#include <iostream>
#include <string>
#include <vector>
#include <cctype>
#include <clocale>
#include <cstdlib>
#include <cwchar>
#include <iterator>
#include "syntax_tree.h"
#include "semantic.h"

using namespace std;

struct Node {
    int next[26];
    bool end;

    Node() {
        for (int i = 0; i < 26; i++) {
            next[i] = -1;
        }
        end = false;
    }
};

struct Trie {
    vector<Node> nodes;

    Trie() {
        nodes.push_back(Node());
    }

    void add(string word) {
        int nodeIndex = 0;
        for (char c : word) {
            int k = c - 'a';
            if (nodes[nodeIndex].next[k] == -1) {
                nodes[nodeIndex].next[k] = nodes.size();
                nodes.push_back(Node());
            }
            nodeIndex = nodes[nodeIndex].next[k];
        }
        nodes[nodeIndex].end = true;
    }

    bool contains(string word) const {
        int nodeIndex = 0;
        for (char c : word) {
            if (c < 'a' || c > 'z') {
                return false;
            }
            int k = c - 'a';
            if (nodes[nodeIndex].next[k] == -1) {
                return false;
            }
            nodeIndex = nodes[nodeIndex].next[k];
        }
        return nodes[nodeIndex].end;
    }
};

bool letter(char c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z');
}

bool digit(char c) {
    return c >= '0' && c <= '9';
}

string escapedValue(const string& value) {
    const char* hex = "0123456789abcdef";
    string result;
    for (unsigned char c : value) {
        if (c == '\n') result += "\\n";
        else if (c == '\r') result += "\\r";
        else if (c == '\t') result += "\\t";
        else if (c < 32 || c == 127) {
            result += "\\x";
            result += hex[c >> 4];
            result += hex[c & 15];
        } else {
            result += static_cast<char>(c);
        }
    }
    return result;
}

void printToken(const Token& token) {
    cout << token.line << '\t'
         << token.column << '\t'
         << token.type << '\t'
         << escapedValue(token.value) << '\n';
}

size_t displayWidth(const string& text) {
    size_t width = 0;
    mbstate_t state = {};
    for (size_t i = 0; i < text.size();) {
        wchar_t character;
        size_t length = mbrtowc(&character, text.data() + i, text.size() - i, &state);
        if (length == size_t(-1) || length == size_t(-2)) {
            state = {};
            i++;
            width++;
        } else {
            int columns = wcwidth(character);
            if (columns > 0) width += columns;
            i += length == 0 ? 1 : length;
        }
    }
    return width;
}

void printTree(const SyntaxTree& tree, const vector<Token>& tokens) {
    struct Branch {
        size_t node, nextChild;
        bool last;
    };
    struct Row {
        string text;
        const Token* token;
        size_t width;
    };

    if (!setlocale(LC_CTYPE, "") || MB_CUR_MAX == 1) setlocale(LC_CTYPE, "en_US.UTF-8");
    const size_t tabWidth = 8;
    size_t widest = 0;
    vector<Row> rows;
    vector<Branch> path = {{0, 0, true}};
    while (!path.empty()) {
        Branch& parent = path.back();
        const auto& children = tree.nodes[parent.node].children;
        if (parent.nextChild == children.size()) {
            path.pop_back();
            continue;
        }

        size_t index = children[parent.nextChild++];
        bool last = parent.nextChild == children.size();
        string text;
        if (path.size() <= 12) {
            for (size_t i = 1; i < path.size(); i++) {
                text += path[i].last ? "    " : "│   ";
            }
        } else {
            text = '[' + to_string(path.size()) + "] ";
        }
        text += last ? "└── " : "├── ";

        const auto& node = tree.nodes[index];
        if (node.rule) {
            rows.push_back({text + node.rule, nullptr, 0});
        } else {
            const Token& token = tokens[node.token];
            text += escapedValue(token.value);
            size_t width = displayWidth(text);
            if (width > widest) widest = width;
            rows.push_back({text, &token, width});
        }
        if (!node.children.empty()) path.push_back({index, 0, last});
    }

    size_t target = widest / tabWidth + 1;
    cout << tree.nodes[0].rule << '\n';
    for (const Row& row : rows) {
        cout << row.text;
        if (row.token) {
            cout << string(target - row.width / tabWidth, '\t')
                 << '[' << row.token->line << ':' << row.token->column << ']';
        }
        cout << '\n';
    }
}

enum State { START, WORD, NUMBER, QUOTED, LINE_COMMENT, BLOCK_COMMENT };

vector<Token> analyze(const string& code, const Trie& keywords) {
    State state = START;
    vector<Token> tokens;
    size_t i = 0;
    size_t commentStart = 0;
    int line = 1;
    int column = 1;
    int tokenLine = 1;
    int tokenColumn = 1;

    auto addToken = [&](const string& type, const string& value) {
        tokens.push_back({type, value, tokenLine, tokenColumn});
    };

    auto advance = [&](int count = 1) {
        while (count > 0 && i < code.size()) {
            unsigned char current = static_cast<unsigned char>(code[i]);
            if (current == '\r') {
                line++;
                column = 1;
            } else if (current == '\n') {
                if (i == 0 || code[i - 1] != '\r') line++;
                column = 1;
            } else if ((current & 0xC0) != 0x80) {
                column++;
            }
            i++;
            count--;
        }
    };

    string token;
    char quote = 0;
    bool dot = false;
    bool badNumber = false;
    bool escaped = false;
    bool badQuote = false;
    int charCount = 0;
    const string operators = "+-*/%<>=!,";
    const string delimiters = "(){}[];:";

    while (i < code.size() || state != START) {
        bool eof = i == code.size();
        char c = eof ? '\0' : code[i];

        switch (state) {
        case START:
            if (!isspace(static_cast<unsigned char>(c))) {
                tokenLine = line;
                tokenColumn = column;
            }
            if (isspace(static_cast<unsigned char>(c))) {
                advance();
            } else if (letter(c) || c == '_') {
                token = c;
                advance();
                state = WORD;
            } else if (digit(c)) {
                token = c;
                dot = badNumber = false;
                advance();
                state = NUMBER;
            } else if (c == '"' || c == '\'') {
                quote = c;
                token = c;
                escaped = badQuote = false;
                charCount = 0;
                advance();
                state = QUOTED;
            } else if (code.compare(i, 2, "//") == 0) {
                advance(2);
                state = LINE_COMMENT;
            } else if (code.compare(i, 2, "/*") == 0) {
                commentStart = i;
                advance(2);
                state = BLOCK_COMMENT;
            } else {
                string two = code.substr(i, 2);
                if (two == "==" || two == "!=" || two == "<=" ||
                    two == ">=" || two == "&&" || two == "||" ||
                    two == "++" || two == "--" || two == "+=" ||
                    two == "-=" || two == "*=" || two == "/=" ||
                    two == "%=") {
                    addToken("operator", two);
                    advance(2);
                } else {
                    string type;
                    if (operators.find(c) != string::npos) type = "operator";
                    else if (delimiters.find(c) != string::npos) type = "delimiter";
                    else type = "unknown";
                    addToken(type, string(1, c));
                    advance();
                }
            }
            break;

        case WORD:
            if (!eof && (letter(c) || digit(c) || c == '_')) {
                token += c;
                advance();
            } else {
                if (token == "true" || token == "false") addToken("bool_lit", token);
                else if (keywords.contains(token)) addToken("keyword", token);
                else addToken("id", token);
                state = START;
            }
            break;

        case NUMBER:
            if (!eof && (digit(c) || letter(c) || c == '_' || c == '.')) {
                if (c == '.') {
                    if (dot) badNumber = true;
                    dot = true;
                } else if (!digit(c)) {
                    badNumber = true;
                }
                token += c;
                advance();
            } else {
                if (token.back() == '.') badNumber = true;
                string numType = badNumber ? "unknown" : (dot ? "float_lit" : "int_lit");
                addToken(numType, token);
                state = START;
            }
            break;

        case QUOTED:
            if (eof || c == '\n' || c == '\r') {
                addToken("unknown", token);
                state = START;
            } else {
                token += c;
                advance();
                if (escaped) {
                    if (string("ntr0\\\"'").find(c) == string::npos) badQuote = true;
                    charCount++;
                    escaped = false;
                } else if (c == '\\') {
                    escaped = true;
                } else if (c == quote) {
                    if (quote == '\'' && charCount != 1) badQuote = true;
                    string quoteType = badQuote ? "unknown" : (quote == '\'' ? "char_lit" : "str_lit");
                    addToken(quoteType, token);
                    state = START;
                } else {
                    charCount++;
                }
            }
            break;

        case LINE_COMMENT:
            if (eof) state = START;
            else {
                advance();
                if (c == '\n' || c == '\r') state = START;
            }
            break;

        case BLOCK_COMMENT:
            if (eof) {
                addToken("unknown", code.substr(commentStart));
                state = START;
            } else if (code.compare(i, 2, "*/") == 0) {
                advance(2);
                state = START;
            } else {
                advance();
            }
            break;
        }
    }
    tokens.push_back({"eof", "", line, column});
    return tokens;
}

struct SyntaxError {
    string expected;
};

struct Parser {
    enum BlockEnd { BLOCK_END, IF_END, DO_END };
    enum ExpressionEnd { EXPRESSION_END, OPERATOR_END, GROUP_END, INDEX_END, CALL_END };
    enum Priority {
        NO_OPERATOR, COMMA, LOGICAL_OR, LOGICAL_AND, EQUALITY,
        COMPARISON, ADDITIVE, MULTIPLICATIVE
    };

    struct ExpressionFrame {
        int minPriority;
        ExpressionEnd end;
        bool postfixAllowed;
        size_t firstChild;
        size_t unaryCount;
    };

    struct OpenBlock {
        BlockEnd end;
        bool insideStatement;
    };

    const vector<Token>& tokens;
    size_t pos;
    SyntaxTree tree;

    Parser(const vector<Token>& tokens, bool showTree) : tokens(tokens), pos(0), tree(showTree) {}

    const Token& current() const {
        return tokens[pos];
    }

    void advance() {
        tree.addToken(pos);
        pos++;
    }

    bool take(const char* value) {
        if (current().value != value) return false;
        advance();
        return true;
    }

    void expect(const char* value) {
        if (!take(value)) throw SyntaxError{string("«") + value + "»"};
    }

    void expectType(const string& type, const string& expected) {
        if (current().type != type) throw SyntaxError{expected};
        advance();
    }

    bool numberType() const {
        const string& value = current().value;
        return value == "int" || value == "double";
    }

    bool variableType() const {
        const string& value = current().value;
        return numberType() || value == "bool" || value == "char" || value == "string";
    }

    bool literal() const {
        const string& type = current().type;
        return type == "int_lit" || type == "float_lit" || type == "bool_lit" ||
               type == "char_lit" || type == "str_lit";
    }

    bool startsExpression() const {
        const string& value = current().value;
        return current().type == "id" || literal() || value == "(" ||
               value == "!" || value == "+" || value == "-";
    }

    void program() {
        TreeRule rule(tree, "Программа", pos);
        while (current().type != "eof") {
            if (current().value == "func") function();
            else if (variableType()) declaration();
            else throw SyntaxError{"объявление переменной или функции (func)"};
        }
    }

    void function() {
        TreeRule rule(tree, "Функция", pos);
        expect("func");
        if (!take("void")) {
            if (!variableType()) throw SyntaxError{"тип результата функции"};
            advance();
        }
        expectType("id", "имя функции");
        expect("(");
        if (!take(")")) {
            do {
                TreeRule parameter(tree, "Параметр", pos);
                if (!variableType()) throw SyntaxError{"тип параметра"};
                advance();
                expectType("id", "имя параметра");
            } while (take(","));
            expect(")");
        }
        block();
    }

    void declaration() {
        TreeRule rule(tree, "Объявление", pos);
        bool arrayAllowed = numberType();
        advance();
        expectType("id", "имя переменной");
        if (arrayAllowed && take("[")) {
            expectType("int_lit", "целый размер массива");
            expect("]");
            if (take("=")) {
                expect("{");
                arguments();
                expect("}");
            }
        } else if (take("=")) {
            expression();
        }
        expect(";");
    }

    void block() {
        vector<OpenBlock> endings;
        openBlock(endings);
        while (!endings.empty()) {
            if (take("}")) {
                OpenBlock block = endings.back();
                endings.pop_back();
                tree.close();
                if (block.end == IF_END && take("else")) {
                    openBlock(endings, BLOCK_END, true);
                    continue;
                }
                if (block.end == DO_END) {
                    expect("while");
                    condition();
                    expect(";");
                }
                if (block.insideStatement) tree.close();
            } else if (current().type == "eof") {
                expect("}");
            } else {
                statement(endings);
            }
        }
    }

    void openBlock(vector<OpenBlock>& endings, BlockEnd end = BLOCK_END, bool insideStatement = false) {
        tree.open("Блок", pos);
        expect("{");
        endings.push_back({end, insideStatement});
    }

    void statement(vector<OpenBlock>& endings) {
        if (variableType()) {
            declaration();
            return;
        }
        if (current().value == "{") {
            openBlock(endings);
            return;
        }

        tree.open(current().type == "keyword" ? current().value.c_str() : "Инструкция", pos);
        if (take("if")) {
            condition();
            openBlock(endings, IF_END, true);
            return;
        } else if (take("while")) {
            condition();
            openBlock(endings, BLOCK_END, true);
            return;
        } else if (take("do")) {
            openBlock(endings, DO_END, true);
            return;
        } else if (take("for")) {
            forHeader();
            openBlock(endings, BLOCK_END, true);
            return;
        } else if (take("return")) {
            if (!take(";")) {
                expression();
                expect(";");
            }
        } else if (take("break") || take("continue")) {
            expect(";");
        } else if (take("goto")) {
            expectType("id", "имя метки");
            expect(";");
        } else if (take("read")) {
            expect("(");
            do {
                expectType("id", "имя переменной для чтения");
                if (take("[")) index();
            } while (take(","));
            expect(")");
            expect(";");
        } else if (take("print")) {
            expect("(");
            arguments();
            expect(")");
            expect(";");
        } else if (startsExpression()) {
            simpleStatement(";", true);
        } else {
            throw SyntaxError{"инструкция или «}»"};
        }
        tree.close();
    }

    void condition() {
        TreeRule rule(tree, "Условие", pos);
        expect("(");
        expression();
        expect(")");
    }

    void forHeader() {
        TreeRule rule(tree, "Заголовок цикла", pos);
        expect("(");
        if (!take(";")) {
            if (variableType()) declaration();
            else simpleStatement(";");
        }
        if (!take(";")) {
            expression();
            expect(";");
        }
        if (!take(")")) simpleStatement(")");
    }

    void simpleStatement(const char* end, bool labelAllowed = false) {
        if (current().type == "id") {
            TreeRule rule(tree, "Выражение", pos);
            advance();
            if (labelAllowed && take(":")) {
                tree.rename("Метка");
                return;
            }
            if (current().value == "[") {
                tree.wrap("Индекс", 0);
                expect("[");
                index();
                tree.close();
            }
            if (take("=")) {
                tree.rename("Присваивание");
                expression();
            } else {
                expressionBody(COMMA, true);
            }
        } else {
            expression();
        }
        expect(end);
    }

    void index() {
        expression();
        expect("]");
    }

    void arguments() {
        do {
            expression(LOGICAL_OR);
        } while (take(","));
    }

    int priority(const string& value) const {
        if (value == ",") return COMMA;
        if (value == "||") return LOGICAL_OR;
        if (value == "&&") return LOGICAL_AND;
        if (value == "==" || value == "!=") return EQUALITY;
        if (value == "<" || value == ">" || value == "<=" || value == ">=") return COMPARISON;
        if (value == "+" || value == "-") return ADDITIVE;
        if (value == "*" || value == "/" || value == "%") return MULTIPLICATIVE;
        return NO_OPERATOR;
    }

    void expression(int minPriority = COMMA) {
        TreeRule rule(tree, "Выражение", pos);
        expressionBody(minPriority, false);
    }

    void expressionBody(int minPriority, bool afterIdentifier) {
        vector<ExpressionFrame> frames = {{minPriority, EXPRESSION_END, afterIdentifier, 0, 0}};
        bool needOperand = !afterIdentifier;

        while (!frames.empty()) {
            ExpressionFrame& frame = frames.back();
            if (needOperand) {
                while (current().value == "!" || current().value == "+" || current().value == "-") {
                    tree.open("Унарная операция", pos);
                    advance();
                    frame.unaryCount++;
                }
                if (current().type == "id") {
                    advance();
                    frame.postfixAllowed = true;
                } else if (literal()) {
                    advance();
                } else if (current().value == "(") {
                    tree.open("Группа", pos);
                    expect("(");
                    frames.push_back({COMMA, GROUP_END, false, tree.childCount(), 0});
                    continue;
                } else {
                    throw SyntaxError{"выражение"};
                }
                needOperand = false;
            }

            if (frame.postfixAllowed) {
                size_t first = frame.unaryCount ? 1 : frame.firstChild;
                if (current().value == "[") {
                    tree.wrap("Индекс", first);
                    expect("[");
                    frames.push_back({COMMA, INDEX_END, false, tree.childCount(), 0});
                    needOperand = true;
                    continue;
                }
                if (current().value == "(") {
                    tree.wrap("Вызов", first);
                    expect("(");
                    if (!take(")")) {
                        frames.push_back({LOGICAL_OR, CALL_END, false, tree.childCount(), 0});
                        needOperand = true;
                    } else {
                        tree.close();
                    }
                    continue;
                }
                frame.postfixAllowed = false;
            }

            while (frame.unaryCount > 0) {
                tree.close();
                frame.unaryCount--;
            }

            int level = priority(current().value);
            if (level >= frame.minPriority) {
                tree.wrap("Бинарная операция", frame.firstChild);
                advance();
                frames.push_back({level + 1, OPERATOR_END, false, tree.childCount(), 0});
                needOperand = true;
            } else if (frame.end == CALL_END && take(",")) {
                frame.firstChild = tree.childCount();
                needOperand = true;
            } else {
                if (frame.end == GROUP_END || frame.end == CALL_END) expect(")");
                else if (frame.end == INDEX_END) expect("]");
                if (frame.end != EXPRESSION_END) tree.close();
                frames.pop_back();
            }
        }
    }
};

int main(int argc, char* argv[]) {
    bool lexOnly = argc == 2 && string(argv[1]) == "--lex";
    bool syntaxOnly = argc == 2 && string(argv[1]) == "--syntax";
    bool semanticOnly = argc == 2 && string(argv[1]) == "--semantic";
    bool showTree = argc == 2 && string(argv[1]) == "--tree";
    if (argc != 1 && !lexOnly && !syntaxOnly && !semanticOnly && !showTree) {
        cerr << "Использование: " << argv[0] << " [--lex | --syntax | --semantic | --tree] < файл\n";
        return 1;
    }

    Trie keywords;
    string words[] = {
        "func", "int", "double", "bool", "char", "string", "void",
        "if", "else", "for", "while", "do", "break", "continue",
        "goto", "return", "read", "print"
    };
    for (string word : words) keywords.add(word);

    string code((istreambuf_iterator<char>(cin)), istreambuf_iterator<char>());
    vector<Token> tokens = analyze(code, keywords);
    const Token* unknown = nullptr;
    for (const Token& token : tokens) {
        if (token.type == "eof") break;
        if (lexOnly || argc == 1) printToken(token);
        if (token.type == "unknown" && unknown == nullptr) unknown = &token;
    }

    if (lexOnly) return unknown == nullptr ? 0 : 1;
    if (unknown != nullptr) {
        cerr << "Лексическая ошибка. Строка " << unknown->line
             << ", столбец " << unknown->column << ". Неизвестная лексема.\n";
        return 1;
    }

    Parser parser(tokens, !syntaxOnly);
    try {
        parser.program();
    } catch (const SyntaxError& error) {
        const Token& token = parser.current();
        cerr << "Синтаксическая ошибка. Строка " << token.line
             << ", столбец " << token.column << ". Ожидается " << error.expected
             << ". Найдено ";
        if (token.type == "eof") {
            cerr << "конец файла";
        } else {
            cerr << "«" << escapedValue(token.value) << "»";
        }
        cerr << ".\n";
        return 1;
    }

    if (showTree) {
        printTree(parser.tree, tokens);
        return 0;
    }
    if (!semanticOnly) cerr << "Синтаксических ошибок нет.\n";
    if (syntaxOnly) return 0;

    try {
        SemanticAnalyzer analyzer(parser.tree, tokens);
        analyzer.check();
    } catch (const SemanticError& error) {
        const Token& token = tokens[error.pos];
        cerr << "Семантическая ошибка. Строка " << token.line
             << ", столбец " << token.column << ". " << error.message << '\n';
        return 1;
    }
    cerr << "Семантических ошибок нет.\n";
    return 0;
}
