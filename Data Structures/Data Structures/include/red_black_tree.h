#ifndef RED_BLACK_TREE_H
#define RED_BLACK_TREE_H

#include"tree_core.h"

enum class _NodeColor : bool {
	RED,
	BLACK
};

template<class ValueT>
struct _RBTreeNode : public _BSTreeNode<ValueT, _RBTreeNode<ValueT>> {
private:
	using _BaseNode = _BSTreeNode<ValueT, _RBTreeNode<ValueT>>;

public:
	using node_pointer	= typename _BaseNode::node_pointer;
	using value_type	= typename _BaseNode::value_type;

	_RBTreeNode() = default;

	_RBTreeNode(const _RBTreeNode&)				= delete;
	_RBTreeNode& operator=(const _RBTreeNode&)	= delete;

	[[nodiscard]] static node_pointer construct_head() {
		// Construct empty head sentinel with no value
		const auto newHead = _BaseNode::construct_head();
		newHead->color = _NodeColor::BLACK;
		return newHead;
	}

	template<class... Args>
	[[nodiscard]] static node_pointer construct_node(node_pointer head, Args&&... args) {
		// Construct node with value from args
		const auto newNode = _BaseNode::construct_node(head, std::forward<Args>(args)...);
		newNode->color = _NodeColor::RED;
		return newNode;
	}

	_NodeColor color; // 1 byte boolean, whether node is red or black
};

template<
	class ValueT,
	class SizeT,
	class DiffT,
	class Ptr,
	class ConstPtr,
	class Ref,
	class ConstRef,
	class NodeT
>
class _RBTreeCore : public
	_BSTreeCore<ValueT, SizeT, DiffT, Ptr, ConstPtr, Ref, ConstRef, NodeT>
{
private:
	using _BaseVal = _BSTreeCore<ValueT, SizeT, DiffT, Ptr, ConstPtr, Ref, ConstRef, NodeT>;

public:
	using node_type		= typename _BaseVal::node_type;
	using node_pointer	= typename _BaseVal::node_pointer;

public:
	using _BaseVal::head;
	using _BaseVal::size;

	_RBTreeCore() = default;

	node_pointer insert(const _NodeLocation<node_pointer> location, node_pointer newNode) noexcept {
		// Insert newNode at location
		_BaseVal::invalidate_bfs_cache();

		++size;

		newNode->color	= _NodeColor::RED; // Inserted node must be red
		newNode->parent = location.parent;
		if (location.parent == head) {
			head->left		= newNode;
			head->right		= newNode;
			head->parent	= newNode;
			newNode->color	= _NodeColor::BLACK; // Root node must be black
			return newNode;
		}

		if (location.child == _NodeChild::LEFT) {
			location.parent->left = newNode;
			if (location.parent == head->left) {
				head->left = newNode;
			}
		}
		else if (location.child == _NodeChild::RIGHT) { // Insert as right child
			location.parent->right = newNode;
			if (location.parent == head->right) { // New max node, update head->right
				head->right = newNode;
			}
		}

		this->_fix_insert(newNode);
		return newNode;
	}

	node_pointer extract(_BSTreeConstIterator<_RBTreeCore> where) noexcept {
		// Extract node pointer by where
		_BaseVal::invalidate_bfs_cache();

		--size;

		const node_pointer extracted = where.get_node();
		++where; // Advance iterator for return

		node_pointer fixNode;
		node_pointer fixParent;
		node_pointer currNode = extracted;

		if (currNode->left->isNil) {
			fixNode = currNode->right;
		}
		else if (currNode->right->isNil) {
			fixNode = currNode->left;
		}
		else {
			currNode	= where.get_node();
			fixNode		= currNode->right;
		}

		if (currNode == extracted) { // At most one subtree to reattach
			fixParent = extracted->parent;
			if (!fixNode->isNil) {
				fixNode->parent = fixParent;
			}

			if (head->parent == extracted) {
				head->parent = fixNode;
			}
			else if (fixParent->left == extracted) {
				fixParent->left = fixNode;
			}
			else {
				fixParent->right = fixNode;
			}

			if (head->left == extracted) {
				head->left = fixNode->isNil ? fixParent : _BaseVal::min(fixNode);
			}

			if (head->right == extracted) {
				head->right = fixNode->isNil ? fixParent : _BaseVal::max(fixNode);
			}
		}
		else { // Two subtrees to reattach
			extracted->left->parent = currNode;
			currNode->left = extracted->left;

			if (currNode == extracted->right) {
				fixParent = currNode;
			}
			else {
				fixParent = currNode->parent;
				if (!fixNode->isNil) {
					fixNode->parent = fixParent;
				}

				fixParent->left				= fixNode;
				currNode->right				= extracted->right;
				extracted->right->parent	= currNode;
			}

			if (head->parent == extracted) {
				head->parent = currNode;
			}
			else if (extracted->parent->left == extracted) {
				extracted->parent->left = currNode;
			}
			else {
				extracted->parent->right = currNode;
			}

			currNode->parent = extracted->parent;
			std::swap(currNode->color, extracted->color);
		}

		if (extracted->color == _NodeColor::BLACK) {
			this->_fix_extract(fixNode, fixParent);
		}
		return extracted;
	}

	template<class T>
	node_pointer copy_node(node_pointer node, T&& val) {
		// Construct new node by copying or moving from node->value, preserving metadata
		const auto newNode = node_type::construct_node(head, std::forward<T>(val));
		newNode->color = node->color;
		return newNode;
	}

private:
	void _fix_insert(node_pointer newNode) {
		for (node_pointer currNode = newNode; currNode->parent->color == _NodeColor::RED;) {
			if (currNode->parent == currNode->parent->parent->left) { // Red-red in left subtree
				const node_pointer right_uncle = currNode->parent->parent->right;
				if (right_uncle->color == _NodeColor::RED) {
					right_uncle->color				= _NodeColor::BLACK;
					currNode->parent->color			= _NodeColor::BLACK;
					currNode->parent->parent->color = _NodeColor::RED;
					currNode = currNode->parent->parent;
				}
				else {
					if (currNode == currNode->parent->right) { // currNode is right child
						currNode = currNode->parent;
						_BaseVal::rotate_left(currNode);
					}

					currNode->parent->color			= _NodeColor::BLACK;
					currNode->parent->parent->color = _NodeColor::RED;
					_BaseVal::rotate_right(currNode->parent->parent);
				}
			}
			else { // Red-red in right subtree
				const node_pointer left_uncle = currNode->parent->parent->left;
				if (left_uncle->color == _NodeColor::RED) {
					left_uncle->color				= _NodeColor::BLACK;
					currNode->parent->color			= _NodeColor::BLACK;
					currNode->parent->parent->color = _NodeColor::RED;
					currNode = currNode->parent->parent;
				}
				else {
					if (currNode == currNode->parent->left) { // currNode is left child
						currNode = currNode->parent;
						_BaseVal::rotate_right(currNode);
					}

					currNode->parent->color			= _NodeColor::BLACK;
					currNode->parent->parent->color = _NodeColor::RED;
					_BaseVal::rotate_left(currNode->parent->parent);
				}
			}
		}

		head->parent->color = _NodeColor::BLACK; // Root node must be black
	}

	void _fix_extract(node_pointer fixNode, node_pointer fixParent) {
		for (; fixNode != head->parent && fixNode->color == _NodeColor::BLACK; fixParent = fixNode->parent) {
			if (fixNode == fixParent->left) { // Fix left subtree
				node_pointer currNode = fixParent->right;
				if (currNode->color == _NodeColor::RED) {
					currNode->color		= _NodeColor::BLACK;
					fixParent->color	= _NodeColor::RED;

					_BaseVal::rotate_left(fixParent);
					currNode = fixParent->right;
				}

				if (currNode->isNil) {
					fixNode = fixParent;
				}
				else if (
					currNode->left->color == _NodeColor::BLACK &&
					currNode->right->color == _NodeColor::BLACK
				) {
					currNode->color = _NodeColor::RED;
					fixNode = fixParent;
				}
				else {
					if (currNode->right->color == _NodeColor::BLACK) {
						currNode->color			= _NodeColor::RED;
						currNode->left->color	= _NodeColor::BLACK;

						_BaseVal::rotate_right(currNode);
						currNode = fixParent->right;
					}

					currNode->color			= fixParent->color;
					currNode->right->color	= _NodeColor::BLACK;
					fixParent->color		= _NodeColor::BLACK;

					_BaseVal::rotate_left(fixParent);
					break;
				}
			}
			else { // Fix right subtree
				node_pointer currNode = fixParent->left;
				if (currNode->color == _NodeColor::RED) {
					currNode->color		= _NodeColor::BLACK;
					fixParent->color	= _NodeColor::RED;

					_BaseVal::rotate_right(fixParent);
					currNode = fixParent->left;
				}

				if (currNode->isNil) {
					fixNode = fixParent;
				}
				else if (
					currNode->left->color == _NodeColor::BLACK &&
					currNode->right->color == _NodeColor::BLACK
				) {
					currNode->color = _NodeColor::RED;
					fixNode = fixParent;
				}
				else {
					if (currNode->left->color == _NodeColor::BLACK) {
						currNode->color			= _NodeColor::RED;
						currNode->right->color	= _NodeColor::BLACK;

						_BaseVal::rotate_left(currNode);
						currNode = fixParent->left;
					}
					currNode->color			= fixParent->color;
					currNode->left->color	= _NodeColor::BLACK;
					fixParent->color		= _NodeColor::BLACK;

					_BaseVal::rotate_right(fixParent);
					break;
				}
			}
		}

		fixNode->color = _NodeColor::BLACK;
	}
};

template<class T, class Comp = std::less<T>>
class RedBlackTree : public _BSTree<
	_BSTreeTraits<T, T, Comp, _RBTreeNode, false>,
	_RBTreeCore
> {
private:
	using _BaseTree = _BSTree<_BSTreeTraits<T, T, Comp, _RBTreeNode, false>, _RBTreeCore>;

public:
	using key_type		= T;
	using key_compare	= Comp;
	using value_compare = typename _BaseTree::value_compare;

	using value_type		= typename _BaseTree::value_type;
	using size_type			= typename _BaseTree::size_type;
	using difference_type	= typename _BaseTree::difference_type;
	using pointer			= typename _BaseTree::pointer;
	using const_pointer		= typename _BaseTree::const_pointer;
	using reference			= typename _BaseTree::reference;
	using const_reference	= typename _BaseTree::const_reference;

	using iterator			= typename _BaseTree::iterator;
	using const_iterator	= typename _BaseTree::const_iterator;

	using reverse_iterator			= typename _BaseTree::reverse_iterator;
	using const_reverse_iterator	= typename _BaseTree::const_reverse_iterator;

	using node_handle			= typename _BaseTree::node_handle;
	using insert_return_type	= typename _BaseTree::insert_return_type;

public:
	RedBlackTree()
		: _BaseTree(key_compare()) {}

	explicit RedBlackTree(const key_compare& comp)
		: _BaseTree(comp) {}

	template<std::input_iterator It, std::sentinel_for<It> Se>
	RedBlackTree(It first, Se last)
		: _BaseTree(std::move(first), std::move(last), key_compare()) {}

	template<std::input_iterator It, std::sentinel_for<It> Se>
	RedBlackTree(It first, Se last, const key_compare& comp)
		: _BaseTree(std::move(first), std::move(last), comp) {}

	RedBlackTree(std::initializer_list<value_type> initList)
		: _BaseTree(initList, key_compare()) {}

	RedBlackTree(std::initializer_list<value_type> initList, const key_compare& comp)
		: _BaseTree(initList, comp) {}

	RedBlackTree(const RedBlackTree& other)
		: _BaseTree(other) {}

	RedBlackTree(RedBlackTree&& other)
		: _BaseTree(std::move(other)) {}

	RedBlackTree& operator=(const RedBlackTree& other) {
		_BaseTree::operator=(other);
		return *this;
	}

	RedBlackTree& operator=(RedBlackTree&& other) noexcept(noexcept(_BaseTree::operator=(std::move(other)))) {
		_BaseTree::operator=(std::move(other));
		return *this;
	}

	RedBlackTree& operator=(std::initializer_list<value_type> initList) {
		_BaseTree::operator=(initList);
		return *this;
	}

	void swap(RedBlackTree& other) noexcept(noexcept(_BaseTree::swap(other))) {
		_BaseTree::swap(other);
	}
};

template<class T, class Comp>
void swap(RedBlackTree<T, Comp>& lhs, RedBlackTree<T, Comp>& rhs) noexcept(noexcept(lhs.swap(rhs))) {
	lhs.swap(rhs);
}

template<class T, class Comp>
[[nodiscard]] bool operator==(const RedBlackTree<T, Comp>& lhs, const RedBlackTree<T, Comp>& rhs) {
	return lhs.size() == rhs.size() &&
		std::equal(lhs.begin(), lhs.end(), rhs.begin(), rhs.end());
}

template<class T, class Comp>
[[nodiscard]] compare::SynthThreeWayCompareResult<T> operator<=>(
	const RedBlackTree<T, Comp>& lhs, const RedBlackTree<T, Comp>& rhs
) {
	return std::lexicographical_compare_three_way(
		lhs.begin(), lhs.end(), rhs.begin(), rhs.end(), compare::SynthThreeWayCompare{}
	);
}

template<class T, class Comp = std::less<T>>
class RedBlackMultiTree : public _BSTree<
	_BSTreeTraits<T, T, Comp, _RBTreeNode, true>,
	_RBTreeCore
> {
private:
	using _BaseTree = _BSTree<_BSTreeTraits<T, T, Comp, _RBTreeNode, true>, _RBTreeCore>;

public:
	using key_type		= T;
	using key_compare	= Comp;
	using value_compare = typename _BaseTree::value_compare;

	using value_type		= typename _BaseTree::value_type;
	using size_type			= typename _BaseTree::size_type;
	using difference_type	= typename _BaseTree::difference_type;
	using pointer			= typename _BaseTree::pointer;
	using const_pointer		= typename _BaseTree::const_pointer;
	using reference			= typename _BaseTree::reference;
	using const_reference	= typename _BaseTree::const_reference;

	using iterator			= typename _BaseTree::iterator;
	using const_iterator	= typename _BaseTree::const_iterator;

	using reverse_iterator			= typename _BaseTree::reverse_iterator;
	using const_reverse_iterator	= typename _BaseTree::const_reverse_iterator;

	using node_handle			= typename _BaseTree::node_handle;
	using insert_return_type	= typename _BaseTree::insert_return_type;

public:
	RedBlackMultiTree()
		: _BaseTree(key_compare()) {}

	explicit RedBlackMultiTree(const key_compare& comp)
		: _BaseTree(comp) {}

	template<std::input_iterator It, std::sentinel_for<It> Se>
	RedBlackMultiTree(It first, Se last)
		: _BaseTree(std::move(first), std::move(last), key_compare()) {}

	template<std::input_iterator It, std::sentinel_for<It> Se>
	RedBlackMultiTree(It first, Se last, const key_compare& comp)
		: _BaseTree(std::move(first), std::move(last), comp) {}

	RedBlackMultiTree(std::initializer_list<value_type> initList)
		: _BaseTree(initList, key_compare()) {}

	RedBlackMultiTree(std::initializer_list<value_type> initList, const key_compare& comp)
		: _BaseTree(initList, comp) {}

	RedBlackMultiTree(const RedBlackMultiTree& other)
		: _BaseTree(other) {}

	RedBlackMultiTree(RedBlackMultiTree&& other)
		: _BaseTree(std::move(other)) {}

	RedBlackMultiTree& operator=(const RedBlackMultiTree& other) {
		_BaseTree::operator=(other);
		return *this;
	}

	RedBlackMultiTree& operator=(RedBlackMultiTree&& other) noexcept(noexcept(_BaseTree::operator=(std::move(other)))) {
		_BaseTree::operator=(std::move(other));
		return *this;
	}

	RedBlackMultiTree& operator=(std::initializer_list<value_type> initList) {
		_BaseTree::operator=(initList);
		return *this;
	}

	template<class... Args>
	iterator emplace(Args&&... args) {
		// Insert by perfectly forwarding args
		return _BaseTree::emplace(std::forward<Args>(args)...).first;
	}

	void swap(RedBlackMultiTree& other) noexcept(noexcept(_BaseTree::swap(other))) {
		_BaseTree::swap(other);
	}
};

template<class T, class Comp>
void swap(RedBlackMultiTree<T, Comp>& lhs, RedBlackMultiTree<T, Comp>& rhs) noexcept(noexcept(lhs.swap(rhs))) {
	lhs.swap(rhs);
}

template<class T, class Comp>
[[nodiscard]] bool operator==(const RedBlackMultiTree<T, Comp>& lhs, const RedBlackMultiTree<T, Comp>& rhs) {
	return lhs.size() == rhs.size() &&
		std::equal(lhs.begin(), lhs.end(), rhs.begin(), rhs.end());
}

template<class T, class Comp>
[[nodiscard]] compare::SynthThreeWayCompareResult<T> operator<=>(
	const RedBlackMultiTree<T, Comp>& lhs, const RedBlackMultiTree<T, Comp>& rhs
) {
	return std::lexicographical_compare_three_way(
		lhs.begin(), lhs.end(), rhs.begin(), rhs.end(), compare::SynthThreeWayCompare{}
	);
}
#endif // RED_BLACK_TREE_H
