#include <iostream>
#include <string>
#include <vector>
#include <unordered_map>
#include <unordered_set>
#include <memory>
#include <variant>
#include <exception>
#include <cctype>

using Value = std::variant<int, std::string, bool>;

enum class ErrorKind { Lex, Syntax, Runtime };

struct Error : std::exception {
    ErrorKind kind;
    int line;
    std::string msg;
    Error(ErrorKind k, int l, std::string m)
        : kind(k), line(l), msg(std::move(m)) {}
    const char* what() const noexcept override { return msg.c_str(); }
};

[[noreturn]] void lexErr(int l, const std::string& m) { throw Error(ErrorKind::Lex, l, m); }
[[noreturn]] void synErr(int l, const std::string& m) { throw Error(ErrorKind::Syntax, l, m); }
[[noreturn]] void runErr(int l, const std::string& m) { throw Error(ErrorKind::Runtime, l, m); }

struct Token {
    std::string text;
    int line;
};

static const std::unordered_set<std::string> twoOps = {
    "==", "!=", ">=", "<="
};

static const std::unordered_set<char> oneOps = {
    '+','-','*','/','(',')','{','}',';',',','=','>','<'
};

std::vector<Token> lexLine(const std::string& s, int line) {
    std::vector<Token> out;
    std::string cur;

    auto flush = [&] {
        if (!cur.empty()) {
            out.push_back({cur, line});
            cur.clear();
        }
    };

    for (size_t i = 0; i < s.size(); ++i) {
        char c = s[i];

        if (std::isspace((unsigned char)c)) {
            flush();
            continue;
        }

        if (c == '"') {
            flush();
            std::string str = "\"";
            ++i;
            while (i < s.size() && s[i] != '"') {
                str.push_back(s[i]);
                ++i;
            }
            if (i >= s.size()) lexErr(line, "unterminated string");
            str.push_back('"');
            out.push_back({str, line});
            continue;
        }

        if (oneOps.count(c)) {
            flush();
            if (i + 1 < s.size()) {
                std::string two{s.substr(i, 2)};
                if (twoOps.count(two)) {
                    out.push_back({two, line});
                    ++i;
                    continue;
                }
            }
            out.push_back({std::string(1, c), line});
            continue;
        }

        cur.push_back(c);
    }

    flush();
    return out;
}

std::vector<Token> lexAll(const std::vector<std::string>& src) {
    std::vector<Token> tokens;
    for (size_t i = 0; i < src.size(); ++i) {
        auto lineTok = lexLine(src[i], (int)i + 1);
        tokens.insert(tokens.end(), lineTok.begin(), lineTok.end());
    }
    return tokens;
}

struct Expr { virtual ~Expr() = default; };

struct NumExpr : Expr {
    int v;
    explicit NumExpr(int x) : v(x) {}
};

struct StrExpr : Expr {
    std::string v;
    explicit StrExpr(std::string x) : v(std::move(x)) {}
};

struct BoolExpr : Expr {
    bool v;
    explicit BoolExpr(bool x) : v(x) {}
};

struct VarExpr : Expr {
    std::string name;
    explicit VarExpr(std::string n) : name(std::move(n)) {}
};

struct BinExpr : Expr {
    std::string op;
    std::unique_ptr<Expr> l, r;
    BinExpr(std::string o, std::unique_ptr<Expr> a, std::unique_ptr<Expr> b)
        : op(std::move(o)), l(std::move(a)), r(std::move(b)) {}
};

struct Stmt {
    enum Type {
        LET, ASSIGN, CALL,
        IF, WHILE,
        FN, RETURN,
        BREAK, CONTINUE
    } type;

    int line;

    std::string name;
    std::unique_ptr<Expr> expr;
    std::unique_ptr<Expr> cond;
    std::vector<std::unique_ptr<Expr>> args;

    std::vector<std::unique_ptr<Stmt>> block;
    std::vector<std::pair<std::unique_ptr<Expr>, std::vector<std::unique_ptr<Stmt>>>> elseifs;
    std::vector<std::unique_ptr<Stmt>> elseblock;

    std::vector<std::string> params;
};


class Parser {
    std::vector<Token> t;
    size_t pos = 0;

public:
    explicit Parser(std::vector<Token> tok) : t(std::move(tok)) {}

    bool end() const { return pos >= t.size(); }
    Token& cur() { return t[pos]; }
    bool match(const std::string& s) {
        if (!end() && cur().text == s) { ++pos; return true; }
        return false;
    }
    void expect(const std::string& s) {
        if (!match(s)) synErr(cur().line, "expected '" + s + "'");
    }

    std::vector<std::unique_ptr<Stmt>> parseProgram() {
        std::vector<std::unique_ptr<Stmt>> out;
        while (!end())
            out.push_back(parseStmt());
        return out;
    }

private:

    std::unique_ptr<Expr> parseExpr() { return parseCmp(); }

    std::unique_ptr<Expr> parseCmp() {
        auto left = parseAdd();
        while (!end()) {
            std::string op = cur().text;
            if (op=="=="||op=="!="||op==">"||op=="<"||op==">="||op=="<=") {
                ++pos;
                auto right = parseAdd();
                left = std::make_unique<BinExpr>(op,std::move(left),std::move(right));
            } else break;
        }
        return left;
    }

    std::unique_ptr<Expr> parseAdd() {
        auto left = parseMul();
        while (!end()) {
            std::string op = cur().text;
            if (op=="+"||op=="-") {
                ++pos;
                auto right = parseMul();
                left = std::make_unique<BinExpr>(op,std::move(left),std::move(right));
            } else break;
        }
        return left;
    }

    std::unique_ptr<Expr> parseMul() {
        auto left = parsePrimary();
        while (!end()) {
            std::string op = cur().text;
            if (op=="*"||op=="/") {
                ++pos;
                auto right = parsePrimary();
                left = std::make_unique<BinExpr>(op,std::move(left),std::move(right));
            } else break;
        }
        return left;
    }

    std::unique_ptr<Expr> parsePrimary() {
        if (match("(")) {
            auto e = parseExpr();
            expect(")");
            return e;
        }

        Token tok = cur();
        ++pos;

        if (tok.text=="true") return std::make_unique<BoolExpr>(true);
        if (tok.text=="false") return std::make_unique<BoolExpr>(false);

        if (tok.text.size()>=2 && tok.text.front()=='"' && tok.text.back()=='"')
            return std::make_unique<StrExpr>(tok.text.substr(1,tok.text.size()-2));

        bool isNum = !tok.text.empty();
        for (char c: tok.text)
            if (!std::isdigit((unsigned char)c)) isNum=false;
        if (isNum) return std::make_unique<NumExpr>(std::stoi(tok.text));

        return std::make_unique<VarExpr>(tok.text);
    }

    std::unique_ptr<Stmt> parseStmt() {
        Token tok = cur();

        if (match("let")) {
            auto s = std::make_unique<Stmt>();
            s->type=Stmt::LET; s->line=tok.line;
            s->name = cur().text; ++pos;
            expect("=");
            s->expr = parseExpr();
            expect(";");
            return s;
        }

        if (match("fn")) {
            auto s = std::make_unique<Stmt>();
            s->type=Stmt::FN; s->line=tok.line;
            s->name = cur().text; ++pos;
            expect("(");
            while (!match(")")) {
                s->params.push_back(cur().text);
                ++pos;
                match(",");
            }
            s->block = parseBlock();
            return s;
        }

        if (match("return")) {
            auto s = std::make_unique<Stmt>();
            s->type=Stmt::RETURN; s->line=tok.line;
            s->expr = parseExpr();
            expect(";");
            return s;
        }

        if (match("break")) {
            auto s = std::make_unique<Stmt>();
            s->type=Stmt::BREAK; s->line=tok.line;
            expect(";");
            return s;
        }

        if (match("continue")) {
            auto s = std::make_unique<Stmt>();
            s->type=Stmt::CONTINUE; s->line=tok.line;
            expect(";");
            return s;
        }

        if (match("if")) {
            auto s = std::make_unique<Stmt>();
            s->type=Stmt::IF; s->line=tok.line;
            expect("(");
            s->cond = parseExpr();
            expect(")");
            s->block = parseBlock();

            while (match("else")) {
                if (match("if")) {
                    expect("(");
                    auto cond = parseExpr();
                    expect(")");
                    auto blk = parseBlock();
                    s->elseifs.push_back({std::move(cond),std::move(blk)});
                } else {
                    s->elseblock = parseBlock();
                    break;
                }
            }
            return s;
        }

        if (match("while")) {
            auto s = std::make_unique<Stmt>();
            s->type=Stmt::WHILE; s->line=tok.line;
            expect("(");
            s->cond = parseExpr();
            expect(")");
            s->block = parseBlock();
            return s;
        }

        if (pos+1<t.size() && t[pos+1].text=="=") {
            auto s = std::make_unique<Stmt>();
            s->type=Stmt::ASSIGN; s->line=tok.line;
            s->name=tok.text; ++pos;
            expect("=");
            s->expr=parseExpr();
            expect(";");
            return s;
        }

        if (pos+1<t.size() && t[pos+1].text=="(") {
            auto s = std::make_unique<Stmt>();
            s->type=Stmt::CALL; s->line=tok.line;
            s->name=tok.text; ++pos;
            expect("(");
            while (!match(")")) {
                s->args.push_back(parseExpr());
                match(",");
            }
            expect(";");
            return s;
        }

        synErr(tok.line,"unknown statement");
    }

    std::vector<std::unique_ptr<Stmt>> parseBlock() {
        expect("{");
        std::vector<std::unique_ptr<Stmt>> out;
        while (!match("}"))
            out.push_back(parseStmt());
        return out;
    }
};

struct ReturnSignal { Value v; };
struct BreakSignal {};
struct ContinueSignal {};

struct Function {
    std::vector<std::string> params;
    std::vector<std::unique_ptr<Stmt>> body;
};

class Interpreter {
    std::vector<std::unordered_map<std::string,Value>> scopes;
    std::unordered_map<std::string,Function> funcs;

public:
    Interpreter() { scopes.emplace_back(); }

    void push() { scopes.emplace_back(); }
    void pop() { scopes.pop_back(); }

    void define(const std::string& n,const Value& v) {
        scopes.back()[n]=v;
    }

    bool assignVariable(const std::string& n,const Value& v) {
        for (auto it=scopes.rbegin();it!=scopes.rend();++it)
            if (it->count(n)) { (*it)[n]=v; return true; }
        return false;
    }

    Value get(const std::string& n,int line) {
        for (auto it=scopes.rbegin();it!=scopes.rend();++it)
            if (it->count(n)) return (*it)[n];
        runErr(line,"undefined variable "+n);
    }

    bool truthy(const Value& v) {
        if (std::holds_alternative<bool>(v)) return std::get<bool>(v);
        if (std::holds_alternative<int>(v)) return std::get<int>(v)!=0;
        return !std::get<std::string>(v).empty();
    }

    Value eval(const Expr* e,int line) {
        if (auto n=dynamic_cast<const NumExpr*>(e)) return n->v;
        if (auto s=dynamic_cast<const StrExpr*>(e)) return s->v;
        if (auto b=dynamic_cast<const BoolExpr*>(e)) return b->v;
        if (auto v=dynamic_cast<const VarExpr*>(e)) return get(v->name,line);

        auto bin=dynamic_cast<const BinExpr*>(e);
        Value L=eval(bin->l.get(),line);
        Value R=eval(bin->r.get(),line);
        std::string op=bin->op;

        if (op == "+") {
            if (std::holds_alternative<int>(L) && std::holds_alternative<int>(R)) {
                return std::get<int>(L) + std::get<int>(R);
            } else if (std::holds_alternative<std::string>(L) && std::holds_alternative<std::string>(R)) {
                return std::get<std::string>(L) + std::get<std::string>(R);
            } else {
                runErr(line, "invalid operands for +");
            }
        }

        if (op == "-" || op == "*" || op == "/") {
            if (std::holds_alternative<int>(L) && std::holds_alternative<int>(R)) {
                int a = std::get<int>(L), b = std::get<int>(R);
                if (op == "-") return a - b;
                if (op == "*") return a * b;
                if (op == "/") {
                    if (b == 0) runErr(line, "division by zero");
                    return a / b;
                }
            } else {
                runErr(line, "invalid operands for " + op);
            }
        }

        if (op == "==" || op == "!=" || op == ">" || op == "<" || op == ">=" || op == "<=") {
            if (std::holds_alternative<int>(L) && std::holds_alternative<int>(R)) {
                int a = std::get<int>(L), b = std::get<int>(R);
                if (op == "==") return a == b;
                if (op == "!=") return a != b;
                if (op == ">") return a > b;
                if (op == "<") return a < b;
                if (op == ">=") return a >= b;
                if (op == "<=") return a <= b;
            } else if (std::holds_alternative<std::string>(L) && std::holds_alternative<std::string>(R)) {
                std::string a = std::get<std::string>(L), b = std::get<std::string>(R);
                if (op == "==") return a == b;
                if (op == "!=") return a != b;
                if (op == ">") return a > b;
                if (op == "<") return a < b;
                if (op == ">=") return a >= b;
                if (op == "<=") return a <= b;
            } else if (std::holds_alternative<bool>(L) && std::holds_alternative<bool>(R)) {
                bool a = std::get<bool>(L), b = std::get<bool>(R);
                if (op == "==") return a == b;
                if (op == "!=") return a != b;
                if (op == ">") return a > b;
                if (op == "<") return a < b;
                if (op == ">=") return a >= b;
                if (op == "<=") return a <= b;
            } else {
                runErr(line, "invalid operands for comparison");
            }
        }

        runErr(line, "invalid operation");
    }

    void execBlock(const std::vector<std::unique_ptr<Stmt>>& block) {
        for (const auto& s:block) exec(*s);
    }

    Value call(const std::string& name,
               const std::vector<std::unique_ptr<Expr>>& args,
               int line) {

        if (name=="print") {
            for (size_t i=0;i<args.size();++i) {
                if (i) std::cout<<" ";
                Value v=eval(args[i].get(),line);
                if (std::holds_alternative<int>(v))
                    std::cout<<std::get<int>(v);
                else if (std::holds_alternative<bool>(v))
                    std::cout<<(std::get<bool>(v)?"true":"false");
                else
                    std::cout<<std::get<std::string>(v);
            }
            std::cout<<"\n";
            return 0;
        }

        if (!funcs.count(name))
            runErr(line,"unknown function "+name);

        Function& f=funcs[name];
        if (args.size()!=f.params.size())
            runErr(line,"argument count mismatch");

        push();
        for (size_t i=0;i<f.params.size();++i)
            define(f.params[i],eval(args[i].get(),line));

        try {
            execBlock(f.body);
        }
        catch (ReturnSignal& r) {
            pop();
            return r.v;
        }

        pop();
        return 0;
    }

    void exec(Stmt& s) {
        if (s.type==Stmt::LET) {
            define(s.name,eval(s.expr.get(),s.line));
            return;
        }

        if (s.type==Stmt::ASSIGN) {
            if (!assignVariable(s.name,eval(s.expr.get(),s.line)))
                runErr(s.line,"undefined variable "+s.name);
            return;
        }

        if (s.type==Stmt::CALL) {
            call(s.name,s.args,s.line);
            return;
        }

        if (s.type==Stmt::FN) {
            Function f;
            f.params = std::move(s.params);
            f.body = std::move(s.block);
            funcs[s.name] = std::move(f);
            return;
        }

        if (s.type==Stmt::RETURN) {
            Value v=eval(s.expr.get(),s.line);
            throw ReturnSignal{v};
        }

        if (s.type==Stmt::BREAK)
            throw BreakSignal();

        if (s.type==Stmt::CONTINUE)
            throw ContinueSignal();

        if (s.type==Stmt::IF) {
            if (truthy(eval(s.cond.get(),s.line))) {
                push();
                try {
                    execBlock(s.block);
                } catch (...) {
                    pop();
                    throw;
                }
                pop();
                return;
            }
            for (auto& p:s.elseifs) {
                if (truthy(eval(p.first.get(),s.line))) {
                    push();
                    try {
                        execBlock(p.second);
                    } catch (...) {
                        pop();
                        throw;
                    }
                    pop();
                    return;
                }
            }
            if (!s.elseblock.empty()) {
                push();
                try {
                    execBlock(s.elseblock);
                } catch (...) {
                    pop();
                    throw;
                }
                pop();
            }
            return;
        }

        if (s.type==Stmt::WHILE) {
            while (truthy(eval(s.cond.get(),s.line))) {
                push();
                try {
                    execBlock(s.block);
                } catch (BreakSignal&) {
                    pop();
                    break;
                } catch (ContinueSignal&) {
                    pop();
                    continue;
                } catch (...) {
                    pop();
                    throw;
                }
                pop();
            }
        }
    }
};

std::vector<std::string> readInput() {
    std::vector<std::string> src;
    std::string line;
    while (true) {
        std::cout << ">>> ";
        if (!std::getline(std::cin, line)) break;
        if (line == "exit") break;
        if (!line.empty())
            src.push_back(line);
    }
    return src;
}

int main() {
    std::cout << "F++ v2\n";

    try {
        auto src = readInput();

        if (src.empty()) return 0;

        auto tokens = lexAll(src);

        Parser parser(tokens);
        auto program = parser.parseProgram();

        Interpreter interp;
        for (const auto& stmt : program) {
            interp.exec(*stmt);
        }
    }
    catch (const Error& e) {
        std::string kind =
            (e.kind == ErrorKind::Lex) ? "LexError" :
            (e.kind == ErrorKind::Syntax) ? "SyntaxError" :
            "RuntimeError";

        std::cout << kind << " at line "
                  << e.line << ": "
                  << e.what() << "\n";
    }

    return 0;
}