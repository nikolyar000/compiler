// compiler.cpp
#include <bits/stdc++.h>
using namespace std;

/* ====== Lexer ====== */
enum TokenKind {TK_EOF, TK_NUM, TK_PLUS, TK_MINUS, TK_MUL, TK_DIV, TK_LP, TK_RP};
struct Token { TokenKind kind; long long val; };

struct Lexer {
    string s; size_t i=0;
    Lexer(const string &str): s(str) {}
    Token next() {
        while (i < s.size() && isspace((unsigned char)s[i])) ++i;
        if (i>=s.size()) return {TK_EOF,0};
        char c = s[i];
        if (isdigit((unsigned char)c)) {
            long long v=0;
            while (i<s.size() && isdigit((unsigned char)s[i])) { v = v*10 + (s[i]-'0'); ++i; }
            return {TK_NUM, v};
        }
        ++i;
        if (c=='+') return {TK_PLUS,0};
        if (c=='-') return {TK_MINUS,0};
        if (c=='*') return {TK_MUL,0};
        if (c=='/') return {TK_DIV,0};
        if (c=='(') return {TK_LP,0};
        if (c==')') return {TK_RP,0};
        throw runtime_error(string("Unknown char: ") + c);
    }
};

/* ====== AST ====== */
struct Node {
    virtual ~Node()=default;
};
struct NumNode : Node { long long val; NumNode(long long v): val(v) {} };
struct BinNode : Node { char op; Node *l,*r; BinNode(char o, Node*L, Node*R):op(o),l(L),r(R){} };
struct UnNode : Node { char op; Node* child; UnNode(char o, Node*ch):op(o),child(ch){} };

/* ====== Parcel (recursive descent) ====== */
struct Parser {
    Lexer lex;
    Token cur;
    Parser(const string &s): lex(s) { cur = lex.next(); }

    void eat(TokenKind k) {
        if (cur.kind == k) cur = lex.next();
        else throw runtime_error("Unexpected token");
    }

    Node* parsePrimary() {
        if (cur.kind == TK_NUM) {
            Node* n = new NumNode(cur.val);
            eat(TK_NUM);
            return n;
        } else if (cur.kind == TK_LP) {
            eat(TK_LP);
            Node* n = parseExpr();
            eat(TK_RP);
            return n;
        } else if (cur.kind == TK_MINUS) {
            eat(TK_MINUS);
            Node* v = parsePrimary();
            return new UnNode('-', v);
        }
        throw runtime_error("Expected primary");
    }

    Node* parseMulDiv() {
        Node* node = parsePrimary();
        while (cur.kind==TK_MUL || cur.kind==TK_DIV) {
            if (cur.kind==TK_MUL) { eat(TK_MUL); node = new BinNode('*', node, parsePrimary()); }
            else { eat(TK_DIV); node = new BinNode('/', node, parsePrimary()); }
        }
        return node;
    }

    Node* parseExpr() {
        Node* node = parseMulDiv();
        while (cur.kind==TK_PLUS || cur.kind==TK_MINUS) {
            if (cur.kind==TK_PLUS) { eat(TK_PLUS); node = new BinNode('+', node, parseMulDiv()); }
            else { eat(TK_MINUS); node = new BinNode('-', node, parseMulDiv()); }
        }
        return node;
    }

    Node* parse() {
        Node* r = parseExpr();
        if (cur.kind != TK_EOF) throw runtime_error("Extra input");
        return r;
    }
};

/* ====== Easy bitecode ======
   Instructions:
    PUSH_CONST <imm>
    ADD, SUB, MUL, DIV
*/
enum Op { OP_PUSH=1, OP_ADD, OP_SUB, OP_MUL, OP_DIV };

using Bytecode = vector<long long>;

void emit(Node* node, Bytecode &bc) {
    if (auto *n = dynamic_cast<NumNode*>(node)) {
        bc.push_back(OP_PUSH);
        bc.push_back(n->val);
    } else if (auto *u = dynamic_cast<UnNode*>(node)) {
        emit(u->child, bc);
        if (u->op == '-') {
            // unary minus: 0 - x
            bc.push_back(OP_PUSH); bc.push_back(0);
            bc.push_back(OP_SUB);
        }
    } else if (auto *b = dynamic_cast<BinNode*>(node)) {
        emit(b->l, bc);
        emit(b->r, bc);
        if (b->op=='+') bc.push_back(OP_ADD);
        else if (b->op=='-') bc.push_back(OP_SUB);
        else if (b->op=='*') bc.push_back(OP_MUL);
        else if (b->op=='/') bc.push_back(OP_DIV);
    }
}

/* ====== VM ====== */
long long runVM(const Bytecode &bc) {
    vector<long long> st;
    for (size_t ip=0; ip<bc.size(); ) {
        long long op = bc[ip++];
        if (op == OP_PUSH) {
            long long imm = bc[ip++];
            st.push_back(imm);
        } else if (op == OP_ADD) {
            long long b = st.back(); st.pop_back();
            long long a = st.back(); st.pop_back();
            st.push_back(a+b);
        } else if (op == OP_SUB) {
            long long b = st.back(); st.pop_back();
            long long a = st.back(); st.pop_back();
            st.push_back(a-b);
        } else if (op == OP_MUL) {
            long long b = st.back(); st.pop_back();
            long long a = st.back(); st.pop_back();
            st.push_back(a*b);
        } else if (op == OP_DIV) {
            long long b = st.back(); st.pop_back();
            long long a = st.back(); st.pop_back();
            st.push_back(a/b); // no checks for /0 for brevity
        } else {
            throw runtime_error("Bad opcode");
        }
    }
    if (st.empty()) throw runtime_error("Empty stack after execution");
    return st.back();
}

/* ====== Utilite delete AST ====== */
void freeNode(Node* n) {
    if (!n) return;
    if (auto *b = dynamic_cast<BinNode*>(n)) { freeNode(b->l); freeNode(b->r); delete b; }
    else if (auto *u = dynamic_cast<UnNode*>(n)) { freeNode(u->child); delete u; }
    else delete n;
}

/* ====== main ====== */
int main() {
    cout << "Enter an arithmetic expression:\n";
    string line;
    if (!getline(cin, line)) return 0;

    try {
        Parser p(line);
        Node* ast = p.parse();
        Bytecode bc;
        emit(ast, bc);
        long long result = runVM(bc);
        cout << "Result: " << result << "\n";
        freeNode(ast);
    } catch (const exception &e) {
        cerr << "Error: " << e.what() << "\n";
    }
    return 0;
}
