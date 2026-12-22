#ifndef SYNTAX_TREE_H
#define SYNTAX_TREE_H

#include <cstddef>
#include <string>
#include <vector>

struct Token {
    std::string type;
    std::string value;
    int line;
    int column;
};

struct SyntaxTree {
    struct Node {
        const char* rule;
        std::size_t token;
        std::size_t parent;
        std::vector<std::size_t> children;
    };

    bool enabled;
    std::size_t active;
    std::vector<Node> nodes;

    explicit SyntaxTree(bool enabled) : enabled(enabled), active(0) {}

    void open(const char* rule, std::size_t token) {
        if (!enabled) {
            return;
        }
        std::size_t nodeIndex = nodes.size();
        if (nodeIndex != 0) {
            nodes[active].children.push_back(nodeIndex);
        }
        nodes.push_back({rule, token, active, {}});
        active = nodeIndex;
    }

    void addToken(std::size_t token) {
        if (!enabled) {
            return;
        }
        nodes[active].children.push_back(nodes.size());
        nodes.push_back({nullptr, token, active, {}});
    }

    void close() {
        if (enabled) {
            active = nodes[active].parent;
        }
    }

    void rename(const char* rule) {
        if (enabled) {
            nodes[active].rule = rule;
        }
    }

    std::size_t childCount() const {
        return enabled ? nodes[active].children.size() : 0;
    }

    void wrap(const char* rule, std::size_t firstChildIndex) {
        if (!enabled) {
            return;
        }
        std::size_t wrapperIndex = nodes.size();
        std::size_t firstToken = nodes[nodes[active].children[firstChildIndex]].token;
        nodes.push_back({rule, firstToken, active, {}});
        auto& parentChildren = nodes[active].children;
        auto& wrappedChildren = nodes[wrapperIndex].children;
        wrappedChildren.assign(
            parentChildren.begin() + firstChildIndex, parentChildren.end());
        for (std::size_t childIndex : wrappedChildren) {
            nodes[childIndex].parent = wrapperIndex;
        }
        parentChildren.resize(firstChildIndex);
        parentChildren.push_back(wrapperIndex);
        active = wrapperIndex;
    }
};

struct TreeRule {
    SyntaxTree& tree;
    std::size_t parent;

    TreeRule(SyntaxTree& tree, const char* rule, std::size_t token)
        : tree(tree), parent(tree.active) {
        tree.open(rule, token);
    }

    ~TreeRule() {
        tree.active = parent;
    }
};

#endif
