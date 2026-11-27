#pragma once
#ifndef TREE_CORE_H
#define TREE_CORE_H

#ifdef DEBUG_MODE
#include<iomanip>
#include<iostream>
#include<queue>
#endif // DEBUG_MODE

#include<ranges>

#include"compare.hpp"
#include"concepts.hpp"
#include"memory.hpp"

template<class It, class NodeHndl>
struct _InsertReturnType {
	It			position;	// Inserted node iterator if inserted, otherwise the duplicate node iterator
	bool		inserted;	// Whether insertion took place
	NodeHndl	node;		// Node handle: Empty if inserted, otherwise contains the node that was not inserted
};

template<class DerivedT, class T>
struct _NodeHandleBase {
	using value_type = T;

	value_type& value() const noexcept {
		const auto& self = static_cast<const DerivedT&>(*this);
		return self.get_pointer()->value;
	}
};

/*
Node handle class serves as storage for nodes extracted from node-based containers.
CRTP is used to support static polymorphism instead of virtual functions because:
	- CRTP resolves polymorphism at compile time.
	- Virtual functions violates zero-overhead principle, adding extra footprint to every instance.
	- Virtual functions requires virtual destructor, introducing more runtime dispatch overhead.
*/
template<template<class...> class Base, class NodeT, class... Types>
class _NodeHandle : public Base<_NodeHandle<Base, NodeT, Types...>, Types...> {
private:
	using _NodePointer = typename NodeT::node_pointer;

	_NodeHandle(_NodePointer ptr) noexcept
		: _ptr(ptr) {}

public:
	template<class, template<class...> class>
	friend class _BSTree;

	_NodeHandle() noexcept
		: _ptr() {}

	_NodeHandle(const _NodeHandle&)				= delete;
	_NodeHandle& operator=(const _NodeHandle&)	= delete;

	_NodeHandle(_NodeHandle&& other) noexcept
		: _ptr(other._release()) {}

	_NodeHandle& operator=(_NodeHandle&& other) noexcept {
		// Always clear node handle, even when self-moving
		this->_clear();
		if (other._ptr && this != std::addressof(other)) { // Take ownership
			_ptr = other._release();
		}
		return *this;
	}

	~_NodeHandle() noexcept {
		this->_clear();
	}

	explicit operator bool() const noexcept {
		return _ptr != nullptr;
	}

	_NodePointer get_pointer() const noexcept {
		return _ptr;
	}

	[[nodiscard]] bool is_empty() const noexcept {
		return _ptr == nullptr;
	}

	void swap(_NodeHandle& other) noexcept {
		using std::swap;
		swap(_ptr, other._ptr);
	}

	friend void swap(_NodeHandle& lhs, _NodeHandle& rhs) noexcept {
		lhs.swap(rhs);
	}

	static _NodeHandle make(_NodePointer ptr) {
		return _NodeHandle(ptr);
	}

private:
	void _clear() noexcept {
		if (_ptr) {
			NodeT::free_node(this->_release());
		}
	}

	_NodePointer _release() noexcept {
		return std::exchange(_ptr, nullptr);
	}

private:
	_NodePointer _ptr;
};

template<class KeyT, class... Args>
struct _InPlaceKeyExtractorBase {
	// By default we can't extract the key in the emplace family and must construct a node we might not use
	static constexpr bool isExtractable = false;
};

template<class KeyT>
struct _InPlaceKeyExtractorBase<KeyT, KeyT> {
	static constexpr bool isExtractable = true;

	static const KeyT& extract(const KeyT& key) noexcept {
		return key;
	}
};

template<class... Args>
using _InPlaceKeyExtractor = _InPlaceKeyExtractorBase<std::remove_cvref_t<Args>...>;

template<class KeyT, class T, class Comp, template<class> class NodeT, bool _isMulti>
class _BSTreeTraits {
public:
	using key_type		= KeyT;
	using value_type	= T;
	using key_compare	= Comp;
	using value_compare = key_compare;

	using node_type		= NodeT<value_type>;
	using node_pointer	= typename node_type::node_pointer;

	using node_handle	= _NodeHandle<_NodeHandleBase, node_type, key_type>;

	static constexpr bool isMulti	= _isMulti;
	static constexpr bool isMap		= false;

	template<class... Args>
	using in_place_key_extractor = _InPlaceKeyExtractor<key_type, Args...>;

	static const key_type& key_from_node(const value_type& val) {
		return val;
	}
};

namespace traversal {
	/*
	Tree traversal order API:
	Provide classes that allow tree iterators to iterate in 3 common traversal orders: PreOrder, InOrder, PostOrder.
	*/

	template<class BSTreeVal>
	struct InOrder {
		using node_pointer = typename BSTreeVal::node_pointer;

		[[nodiscard]] static node_pointer first(node_pointer node) {
			// Get the first in-order node
			return BSTreeVal::min(node);
		}

		[[nodiscard]] static node_pointer last(node_pointer node) {
			// Get the last in-order node
			return BSTreeVal::max(node);
		}

		[[nodiscard]] static node_pointer next(node_pointer node) noexcept {
			// Get the next in-order node
			if (node->right->isNil) {  // Climb upwards, look for right subtree
				for (node_pointer currNode = node->parent;;) {
					// Stop when reaching head or going upwards from a left subtree for the first time
					if (currNode->isNil || node != currNode->right) {
						return currNode; // Go from the rightmost node to head for end()
					}
					node = std::exchange(currNode, currNode->parent);
				}
			}
			return BSTreeVal::min(node->right);
		}

		[[nodiscard]] static node_pointer prev(node_pointer node) noexcept {
			// Get the previous in-order node
			if (node->isNil) { // Go back from end() to the rightmost node
				return node->right;
			}

			if (node->left->isNil) {
				for (node_pointer currNode = node->parent;;) {
					// Stop when reaching head or going upwards from a right subtree for the first time
					if (currNode->isNil || node != currNode->left) {
						return currNode;
					}
					node = std::exchange(currNode, currNode->parent);
				}
			}
			return BSTreeVal::max(node->left);
		}
	};

	template<class BSTreeVal>
	struct PreOrder {
		using node_pointer = typename BSTreeVal::node_pointer;

		[[nodiscard]] static node_pointer first(node_pointer node) {
			// Get the first pre-order node
			return node;
		}

		[[nodiscard]] static node_pointer last(node_pointer node) {
			// Get the last pre-order node
			return BSTreeVal::preorder_last(node);
		}

		[[nodiscard]] static node_pointer next(node_pointer node) noexcept {
			// Get the next pre-order node
			if (!node->left->isNil) {
				return node->left;
			}

			if (!node->right->isNil) {
				return node->right;
			}

			for (node_pointer currNode = node->parent;;) {
				if (currNode->isNil) { // Go from the last node to head for end()
					return currNode;
				}
				// Stop when going upwards from a left subtree whose parent has a right subtree
				if (node == currNode->left && !currNode->right->isNil) {
					return currNode->right;
				}
				node = std::exchange(currNode, currNode->parent);
			}
		}

		[[nodiscard]] static node_pointer prev(node_pointer node) noexcept {
			// Get the previous pre-order node
			if (node->isNil) { // Go back from end() to the last node in pre-order
				return BSTreeVal::preorder_last(node->parent);
			}
			// Go to the last node of the left sibling subtree, otherwise to parent (or head for end())
			const node_pointer parent = node->parent;
			if (parent->isNil || node == parent->left || parent->left->isNil) {
				return parent;
			}
			return BSTreeVal::preorder_last(parent->left);
		}
	};

	template<class BSTreeVal>
	struct PostOrder {
		using node_pointer = typename BSTreeVal::node_pointer;

		[[nodiscard]] static node_pointer first(node_pointer node) {
			// Get the first post-order node
			return BSTreeVal::postorder_first(node);
		}

		[[nodiscard]] static node_pointer last(node_pointer node) {
			// Get the last post-order node
			return node;
		}

		[[nodiscard]] static node_pointer next(node_pointer node) noexcept {
			// Get the next post-order node
			const node_pointer parent = node->parent;
			if (parent->isNil || node == parent->right || parent->right->isNil) {
				return parent;
			}
			return BSTreeVal::postorder_first(parent->right);
		}

		[[nodiscard]] static node_pointer prev(node_pointer node) noexcept {
			// Get the previous post-order node
			if (node->isNil) { // Go back from end() to the root
				return node->parent;
			}

			if (!node->right->isNil) {
				return node->right;
			}

			if (!node->left->isNil) {
				return node->left;
			}

			for (node_pointer currNode = node->parent;;) {
				if (currNode->isNil) {
					return currNode;
				}
				// Stop when going upwards from a right subtree whose parent has a left subtree
				if (node == currNode->right && !currNode->left->isNil) {
					return currNode->left;
				}
				node = std::exchange(currNode, currNode->parent);
			}
		}
	};
}

template<
	class BSTreeVal,
	template<class> class Order = traversal::InOrder
>
class _BSTreeConstIterator {
private:
	using _NodePointer = typename BSTreeVal::node_pointer;

public:
	using traversal_order	= Order<BSTreeVal>;
	using iterator_concept	= std::bidirectional_iterator_tag;
	using iterator_category = std::bidirectional_iterator_tag;
	using value_type		= typename BSTreeVal::value_type;
	using difference_type	= typename BSTreeVal::difference_type;
	using pointer			= typename BSTreeVal::const_pointer;
	using reference			= const value_type&;


	_BSTreeConstIterator() noexcept
		: ptr() {}

	_BSTreeConstIterator(_NodePointer ptr) noexcept
		: ptr(ptr) {}

	[[nodiscard]] reference operator*() const noexcept {
		return ptr->value;
	}

	[[nodiscard]] pointer operator->() const noexcept {
		return static_cast<pointer>(std::addressof(**this));
	}

	_BSTreeConstIterator& operator++() noexcept {
		ptr = traversal_order::next(ptr);
		return *this;
	}

	_BSTreeConstIterator operator++(int) noexcept {
		_BSTreeConstIterator temp = *this;
		++(*this);
		return temp;
	}

	_BSTreeConstIterator& operator--() noexcept {
		ptr = traversal_order::prev(ptr);
		return *this;
	}

	_BSTreeConstIterator operator--(int) noexcept {
		_BSTreeConstIterator temp = *this;
		--(*this);
		return temp;
	}

	[[nodiscard]] bool operator==(const _BSTreeConstIterator& other) const noexcept {
		return ptr == other.ptr;
	}

	template<template<class> class NewOrder>
	[[nodiscard]] _BSTreeConstIterator<BSTreeVal, NewOrder> rebind() const noexcept {
		// Rebind self to a new traversal order, preserving the current node pointer.
		return _BSTreeConstIterator<BSTreeVal, NewOrder>(ptr);
	}

public:
	_NodePointer ptr;
};

template<
	class BSTreeVal,
	template<class> class Order = traversal::InOrder
>
class _BSTreeIterator : public _BSTreeConstIterator<BSTreeVal, Order> {
private:
		using _BaseIter = _BSTreeConstIterator<BSTreeVal, Order>;
		using _BaseIter::_BaseIter;

public:
	using traversal_order	= Order<BSTreeVal>;
	using iterator_concept	= std::bidirectional_iterator_tag;
	using iterator_category = std::bidirectional_iterator_tag;
	using value_type		= typename BSTreeVal::value_type;
	using difference_type	= typename BSTreeVal::difference_type;
	using pointer			= typename BSTreeVal::pointer;
	using reference			= value_type&;

	[[nodiscard]] reference operator*() const noexcept {
		return const_cast<reference>(_BaseIter::operator*());
	}

	[[nodiscard]] pointer operator->() const noexcept {
		return static_cast<pointer>(std::addressof(**this));
	}

	_BSTreeIterator& operator++() noexcept {
		_BaseIter::operator++();
		return *this;
	}

	_BSTreeIterator operator++(int) noexcept {
		_BSTreeIterator temp = *this;
		_BaseIter::operator++();
		return temp;
	}

	_BSTreeIterator& operator--() noexcept {
		_BaseIter::operator--();
		return *this;
	}

	_BSTreeIterator operator--(int) noexcept {
		_BSTreeIterator temp = *this;
		_BaseIter::operator--();
		return temp;
	}

	template<template<class> class NewOrder>
	[[nodiscard]] _BSTreeIterator<BSTreeVal, NewOrder> rebind() const noexcept {
		return _BSTreeIterator<BSTreeVal, NewOrder>(this->ptr);
	}
};

template<class Iter, class ConstIter>
class TreeView : public std::ranges::view_interface<TreeView<Iter, ConstIter>> {
	/*
	Provide an interface for tree/subtree traversal in a specific order.
	All iterators are invalidated whenever the underlying tree is modified.

	TreeView is compatible with range-based for loops and STL algorithms.
	*/
public:
	using iterator			= Iter;
	using const_iterator	= ConstIter;

	using reverse_iterator			= std::reverse_iterator<iterator>;
	using const_reverse_iterator	= std::reverse_iterator<const_iterator>;

public:
	TreeView(iterator root, iterator first, iterator last)
		: _root(root), _first(first), _last(last) {}

	[[nodiscard]] iterator root() noexcept {
		return _root;
	}

	[[nodiscard]] const_iterator root() const noexcept {
		return const_iterator(_root);
	}

	[[nodiscard]] iterator begin() noexcept {
		return _first;
	}

	[[nodiscard]] const_iterator begin() const noexcept {
		return const_iterator(_first);
	}

	[[nodiscard]] iterator end() noexcept {
		return _last;
	}

	[[nodiscard]] const_iterator end() const noexcept {
		return const_iterator(_last);
	}

	[[nodiscard]] const_iterator cbegin() const noexcept {
		return this->begin();
	}

	[[nodiscard]] const_iterator cend() const noexcept {
		return this->end();
	}

	[[nodiscard]] reverse_iterator rbegin() noexcept {
		return reverse_iterator(this->end());
	}

	[[nodiscard]] const_reverse_iterator rbegin() const noexcept {
		return const_reverse_iterator(this->end());
	}

	[[nodiscard]] reverse_iterator rend() noexcept {
		return reverse_iterator(this->begin());
	}

	[[nodiscard]] const_reverse_iterator rend() const noexcept {
		return const_reverse_iterator(this->begin());
	}

	[[nodiscard]] const_reverse_iterator crbegin() const noexcept {
		return this->rbegin();
	}

	[[nodiscard]] const_reverse_iterator crend() const noexcept {
		return this->rend();
	}

	[[nodiscard]] bool is_empty() const noexcept {
		return _first == _last;
	}

private:
	iterator _root;		// Point to the root of subtree
	iterator _first;	// Point to the first node in traversal order

	// Point to the past-the-end node: either head sentinel if traversing the entire tree, 
	// or a node outside the traversal range if traversing a subtree
	iterator _last;
};

enum class _NodeChild {
	LEFT,
	RIGHT,
	UNUSED
};

template<class NodePtr>
struct _NodeLocation {
	NodePtr		parent;	// Parent node under which new node will be inserted
	_NodeChild	child;	// Whether to insert as left or right child
};

template<class NodePtr>
struct _NodeFindResult {
	_NodeLocation<NodePtr>	location;	// Location to insert new node
	NodePtr					bound;		// Lower bound of the find result, used for duplicate checking
};

template<class NodePtr>
struct _NodeFindHintResult {
	_NodeLocation<NodePtr>	location; // Location to insert new node
	bool					isDuplicate;
};

template<class ValueT, class Derived>
struct _BSTreeNode {
	using node_pointer	= Derived*;
	using value_type	= ValueT;

	_BSTreeNode() = default;

	_BSTreeNode(const _BSTreeNode&)				= delete;
	_BSTreeNode& operator=(const _BSTreeNode&)	= delete;

	[[nodiscard]] static node_pointer construct_head() {
		// Construct empty head sentinel with no value
		const auto newHead = static_cast<node_pointer>(memory::allocate(1, sizeof(Derived)));
		memory::construct_at(std::addressof(newHead->left), newHead);
		memory::construct_at(std::addressof(newHead->right), newHead);
		memory::construct_at(std::addressof(newHead->parent), newHead);
		newHead->isNil = true;
		return newHead;
	}

	template<class... Args>
	[[nodiscard]] static node_pointer construct_node(node_pointer head, Args&&... args) {
		// Construct node with value from args
		memory::_NodeAllocateGuard<Derived> guard;
		guard.allocate();
		memory::construct_at(std::addressof(guard.node->value), std::forward<Args>(args)...);
		memory::construct_at(std::addressof(guard.node->left), head);
		memory::construct_at(std::addressof(guard.node->right), head);
		memory::construct_at(std::addressof(guard.node->parent), head);
		guard.node->isNil = false;
		return guard.release();
	}

	static void free_empty_node(node_pointer node) noexcept {
		// Destroy pointer members and deallocate node memory
		memory::destruct_at(std::addressof(node->left));
		memory::destruct_at(std::addressof(node->right));
		memory::destruct_at(std::addressof(node->parent));
		memory::deallocate(node, sizeof(Derived));
	}

	static void free_node(node_pointer node) noexcept {
		// Destroy entire node, along with its value
		memory::destruct_at(std::addressof(node->value));
		free_empty_node(node);
	}

	void replace_child(node_pointer oldChild, node_pointer newChild) noexcept {
		// If oldChild and *this are parent and child, replace oldChild with newChild
		if (isNil) {
			parent = newChild;
		}
		else if (oldChild == left) {
			left = newChild;
		}
		else if (oldChild == right) {
			right = newChild;
		}
		else {
			return;
		}

		if (newChild) {
			newChild->parent = oldChild->parent;
		}
	}

	node_pointer left;		// Left child
	node_pointer right;		// Right child
	node_pointer parent;	// Parent node

	value_type	value;

	bool isNil; // 1 byte boolean, whether node is head sentinel or child of leaf nodes
};

template<class ValueT, class SizeT, class DiffT, class Ptr, class ConstPtr, class NodeT>
class _BSTreeCore {
public:
	using node_type		= NodeT;
	using node_pointer	= typename NodeT::node_pointer;

	using value_type		= ValueT;
	using size_type			= SizeT;
	using difference_type	= DiffT;
	using pointer			= Ptr;
	using const_pointer		= ConstPtr;

public:
	_BSTreeCore() noexcept
		: head(), size(0) {}

	[[nodiscard]] static node_pointer min(node_pointer node)  noexcept {
		// Get the leftmost node in subtree at node
		while (!node->left->isNil) {
			node = node->left;
		}
		return node;
	}

	[[nodiscard]] static node_pointer max(node_pointer node)  noexcept {
		// Get the rightmost node in subtree at node
		while (!node->right->isNil) {
			node = node->right;
		}
		return node;
	}

	[[nodiscard]] static node_pointer preorder_last(node_pointer node) noexcept {
		/*
		Get the last node in pre-order traversal of subtree at node.
		In a balanced BST, this operation takes O(log(N)), while in a non-balanced BST, it takes O(h).
		*/
		while (true) {
			if (!node->right->isNil) { // Prioritize right subtree
				node = node->right;
			}
			else if (!node->left->isNil) {
				node = node->left;
			}
			else {
				return node;
			}
		}
	}

	[[nodiscard]] static node_pointer postorder_first(node_pointer node) noexcept {
		// Get the first node in post-order traversal of subtree at node
		while (true) {
			if (!node->left->isNil) { // Prioritize left subtree
				node = node->left;
			}
			else if (!node->right->isNil) {
				node = node->right;
			}
			else {
				return node;
			}
		}
	}

	void rotate_left(node_pointer oldRoot) noexcept {
		// Perform counter-clockwise rotation on subtree at oldRoot
		const node_pointer parent	= oldRoot->parent;
		const node_pointer newRoot	= oldRoot->right;
		const node_pointer child	= newRoot->left;

		parent->replace_child(oldRoot, newRoot);

		oldRoot->parent = newRoot;
		oldRoot->right	= child;
		newRoot->left	= oldRoot;

		if (!child->isNil) {
			child->parent = oldRoot;
		}
	}

	void rotate_right(node_pointer oldRoot) noexcept {
		// Perform clockwise rotation on subtree at oldRoot
		const node_pointer parent	= oldRoot->parent;
		const node_pointer newRoot	= oldRoot->left;
		const node_pointer child	= newRoot->right;

		parent->replace_child(oldRoot, newRoot);

		oldRoot->parent = newRoot;
		oldRoot->left	= child;
		newRoot->right	= oldRoot;

		if (!child->isNil) { // Reattach newRoot's right child to oldRoot
			child->parent = oldRoot;
		}
	}

	void clear_subtree(node_pointer node) noexcept {
		// Free all nodes recursively, excluding head sentinel
		while (!node->isNil) {
			this->clear_subtree(node->right);
			node_type::free_node(std::exchange(node, node->left));
		}
	}

	void clear() noexcept {
		// Free all nodes
		this->clear_subtree(head->parent);
		node_type::free_empty_node(head);
	}

	void swap(_BSTreeCore& other) noexcept {
		using std::swap;
		swap(head, other.head);
		swap(size, other.size);
	}

	/*
		Sentinel node, serving as end() node.
		All leaf nodes' children point back to head instead of nullptr, forming a closed structure.

		head->left:		points to the leftmost node (min node)
		head->right:	points to the rightmost node (max node)
		head->parent:	points to the actual root node
	*/
	node_pointer	head;
	size_type		size;
};

template<class NodeT>
struct _BSTreeTempNodeGuard {
	// Guard for temporary node construction failure
	using node_type		= NodeT;
	using node_pointer	= typename node_type::node_pointer;

	template<class... Args>
	_BSTreeTempNodeGuard(node_pointer head, Args&&... args)
		: node(node_type::construct_node(head, std::forward<Args>(args)...)) {}

	_BSTreeTempNodeGuard(const _BSTreeTempNodeGuard&)				= delete;
	_BSTreeTempNodeGuard& operator=(const _BSTreeTempNodeGuard&)	= delete;

	~_BSTreeTempNodeGuard() {
		if (node) {
			node_type::free_node(node);
		}
	}

	node_pointer release() noexcept {
		return std::exchange(node, nullptr);
	}

	node_pointer node;
};

template<class BSTreeVal>
struct _TreeConstructGuard {
	// Guard for tree construction failure
	using node_type = typename BSTreeVal::node_type;

	_TreeConstructGuard(BSTreeVal* ptr)
		: ptr(ptr) {
		this->ptr->head = node_type::construct_head();
	}

	_TreeConstructGuard(const _TreeConstructGuard&)				= delete;
	_TreeConstructGuard& operator=(const _TreeConstructGuard&)	= delete;

	~_TreeConstructGuard() noexcept {
		if (ptr) {
			ptr->clear();
		}
	}

	void release() noexcept {
		ptr = nullptr;
	}

	BSTreeVal* ptr;
};

template<class BSTreeVal>
struct _SubtreeCopyGuard {
	// Guard for tree copy failure
	using node_pointer = typename BSTreeVal::node_pointer;

	_SubtreeCopyGuard(BSTreeVal* ptr, node_pointer newRoot)
		: ptr(ptr), newRoot(newRoot) {}

	_SubtreeCopyGuard(const _SubtreeCopyGuard&)				= delete;
	_SubtreeCopyGuard& operator=(const _SubtreeCopyGuard&)	= delete;

	~_SubtreeCopyGuard() noexcept {
		if (ptr) {
			ptr->clear_subtree(newRoot);
		}
	}

	void release() noexcept {
		ptr = nullptr;
	}

	BSTreeVal*		ptr;
	node_pointer	newRoot;
};

template<class Traits, template<class...> class BSTreeVal>
class _BSTree {
public:
	using key_type		= typename Traits::key_type;
	using key_compare	= typename Traits::key_compare;
	using value_compare = typename Traits::value_compare;

	using value_type		= typename Traits::value_type;
	using size_type			= std::size_t;
	using difference_type	= std::ptrdiff_t;
	using pointer			= value_type*;
	using const_pointer		= const value_type*;
	using reference			= value_type&;
	using const_reference	= const value_type&;

protected:
	using _NodeType		= typename Traits::node_type;
	using _NodePointer	= typename Traits::node_pointer;

	using _MyVal = BSTreeVal<value_type, size_type, difference_type, pointer, const_pointer, _NodeType>;

	static constexpr bool _isMulti	= Traits::isMulti;
	static constexpr bool _isMap	= Traits::isMap;

	enum class _CopyStrategy : bool {
		Copy,
		Move
	};

public:
	template<template<class> class Order>
	using iterator_for = std::conditional_t<
		_isMap,
		_BSTreeIterator<_MyVal, Order>,
		_BSTreeConstIterator<_MyVal, Order>
	>;

	template<template<class> class Order>
	using const_iterator_for = _BSTreeConstIterator<_MyVal, Order>;

	template<template<class> class Order>
	using reverse_iterator_for = std::reverse_iterator<iterator_for<Order>>;

	template<template<class> class Order>
	using const_reverse_iterator_for = std::reverse_iterator<const_iterator_for<Order>>;

	using iterator			= iterator_for<traversal::InOrder>;
	using const_iterator	= const_iterator_for<traversal::InOrder>;

	using reverse_iterator			= std::reverse_iterator<iterator>;
	using const_reverse_iterator	= std::reverse_iterator<const_iterator>;

	using node_handle			= typename Traits::node_handle;
	using insert_return_type	= _InsertReturnType<iterator, node_handle>;

public:
	_BSTree()
		: _data(), _comp() {
		_data.head = _NodeType::construct_head();
	}

	_BSTree(const key_compare& comp)
		: _data(), _comp(comp) {
		_data.head = _NodeType::construct_head();
	}

	template<std::input_iterator It, std::sentinel_for<It> Se>
	_BSTree(It first, Se last)
		: _data(), _comp() {
		this->_construct_range(std::move(first), std::move(last));
	}

	template<std::input_iterator It, std::sentinel_for<It> Se>
	_BSTree(It first, Se last, const key_compare& comp)
		: _data(), _comp(comp) {
		this->_construct_range(std::move(first), std::move(last));
	}

	_BSTree(std::initializer_list<value_type> initList)
		: _data(), _comp() {
		this->_construct_range(initList.begin(), initList.end());
	}

	_BSTree(std::initializer_list<value_type> initList, const key_compare& comp)
		: _data(), _comp(comp) {
		this->_construct_range(initList.begin(), initList.end());
	}

	_BSTree(const _BSTree& other)
		: _data(), _comp(other._comp) {
		_TreeConstructGuard<_MyVal> guard(std::addressof(_data));
		this->_copy<_CopyStrategy::Copy>(other);
		guard.release();
	}

	_BSTree(_BSTree&& other) noexcept
		: _data(), _comp(other._comp) { // Intentionally copy _comp
		_data.head = _NodeType::construct_head();
		_data.swap(other._data);
	}

	~_BSTree() noexcept {
		_data.clear();
	}

	_BSTree& operator=(const _BSTree& other) {
		if (this != std::addressof(other)) {
			this->clear();
			this->_copy<_CopyStrategy::Copy>(other);
			_comp = other._comp;
		}
		return *this;
	}

	_BSTree& operator=(_BSTree&& other) noexcept {
		if (this != std::addressof(other)) {
			this->clear();
			_data.swap(other._data);
			_comp = other._comp;
		}
		return *this;
	}

	_BSTree& operator=(std::initializer_list<value_type> initList) {
		this->clear();
		this->insert(initList);
		return *this;
	}

	// Iterators for different traversal orders
	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] iterator_for<Order> root() noexcept {
		return iterator_for<Order>(_data.head->parent);
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_iterator_for<Order> root() const noexcept {
		return const_iterator_for<Order>(_data.head->parent);
	}

	/*
	In the full-tree traversal context, traversal order does not affect the position of the iterator, it only
	determines the iterator type and its traversal steps.
	The following expressions return equivalent iterators (pointing to the same node):
		tree.end<traversal::PreOrder>();
		tree.end<traversal::InOrder>().rebind<traversal::PreOrder>();
	or
		tree.root(); // InOrder by default
		tree.root<traversal::PostOrder>().rebind<traversal::InOrder>();

	However, begin()/cbegin(), rend()/crend()) are exceptions to this.
	begin() selects the starting node for the requested order:
		- In-order: the leftmost node.
		- Pre-order: the root node.
		- Post-order: the leftmost leaf node.

	rebind() preserves the current node; it does not move to the beginning of the new traversal order:
		tree.begin<traversal::PreOrder>();								// Starts at the root.
		
		tree.begin<traversal::InOrder>().rebind<traversal::PreOrder>(); // Stays at the leftmost node.

	These expressions need not point to the same node.
	*/
	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] iterator_for<Order> begin() noexcept {
		return iterator_for<Order>(this->_get_first_node<Order<_MyVal>>());
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_iterator_for<Order> begin() const noexcept {
		return const_iterator_for<Order>(this->_get_first_node<Order<_MyVal>>());
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] iterator_for<Order> end() noexcept {
		return iterator_for<Order>(_data.head);
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_iterator_for<Order> end() const noexcept {
		return const_iterator_for<Order>(_data.head);
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_iterator_for<Order> cbegin() const noexcept {
		return this->begin<Order>();
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_iterator_for<Order> cend() const noexcept {
		return this->end<Order>();
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] reverse_iterator_for<Order> rbegin() noexcept {
		return reverse_iterator_for<Order>(this->end<Order>());
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_reverse_iterator_for<Order> rbegin() const noexcept {
		return const_reverse_iterator_for<Order>(this->end<Order>());
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] reverse_iterator_for<Order> rend() noexcept {
		return reverse_iterator_for<Order>(this->begin<Order>());
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_reverse_iterator_for<Order> rend() const noexcept {
		return const_reverse_iterator_for<Order>(this->begin<Order>());
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_reverse_iterator_for<Order> crbegin() const noexcept {
		return this->rbegin<Order>();
	}

	template<template<class> class Order = traversal::InOrder>
	[[nodiscard]] const_reverse_iterator_for<Order> crend() const noexcept {
		return this->rend<Order>();
	}

	// TreeView for different traversal orders
	template<template<class> class Order>
	[[nodiscard]] auto view() & noexcept {
		return this->_make_view<iterator_for<Order>, const_iterator_for<Order>>(_data.head->parent);
	}

	template<template<class> class Order>
	[[nodiscard]] auto view() const& noexcept {
		return this->_make_view<const_iterator_for<Order>, const_iterator_for<Order>>(_data.head->parent);
	}

	// Prevent creating a TreeView for an rvalue tree, as it can lead to dangling references
	template<template<class> class Order>
	void view() const&& = delete;

	template<
		template<class> class DestOrder,
		template<class> class SrcOrder
	>
	[[nodiscard]] auto view(const_iterator_for<SrcOrder> where) & noexcept {
		return this->_make_view<iterator_for<DestOrder>, const_iterator_for<DestOrder>>(where.ptr);
	}

	template<
		template<class> class DestOrder,
		template<class> class SrcOrder
	>
	[[nodiscard]] auto view(const_iterator_for<SrcOrder> where) const& noexcept {
		return this->_make_view<const_iterator_for<DestOrder>, const_iterator_for<DestOrder>>(where.ptr);
	}

	template<
		template<class> class DestOrder,
		template<class> class SrcOrder
	>
	void view(const_iterator_for<SrcOrder>) const&& = delete;

	[[nodiscard]] auto inorder() & noexcept {
		return this->view<traversal::InOrder>();
	}

	[[nodiscard]] auto inorder() const& noexcept {
		return this->view<traversal::InOrder>();
	}

	void inorder() const&& = delete;

	template<template<class> class Order>
	[[nodiscard]] auto inorder(const_iterator_for<Order> where) & noexcept {
		return this->view<traversal::InOrder>(where);
	}

	template<template<class> class Order>
	[[nodiscard]] auto inorder(const_iterator_for<Order> where) const& noexcept {
		return this->view<traversal::InOrder>(where);
	}

	template<template<class> class Order>
	void inorder(const_iterator_for<Order>) const&& = delete;

	[[nodiscard]] auto preorder() & noexcept {
		return this->view<traversal::PreOrder>();
	}

	[[nodiscard]] auto preorder() const& noexcept {
		return this->view<traversal::PreOrder>();
	}

	void preorder() const&& = delete;

	template<template<class> class Order>
	[[nodiscard]] auto preorder(const_iterator_for<Order> where) & noexcept {
		return this->view<traversal::PreOrder>(where);
	}

	template<template<class> class Order>
	[[nodiscard]] auto preorder(const_iterator_for<Order> where) const& noexcept {
		return this->view<traversal::PreOrder>(where);
	}

	template<template<class> class Order>
	void preorder(const_iterator_for<Order>) const&& = delete;

	[[nodiscard]] auto postorder() & noexcept {
		return this->view<traversal::PostOrder>();
	}

	[[nodiscard]] auto postorder() const& noexcept {
		return this->view<traversal::PostOrder>();
	}

	void postorder() const&& = delete;

	template<template<class> class Order>
	[[nodiscard]] auto postorder(const_iterator_for<Order> where) & noexcept {
		return this->view<traversal::PostOrder>(where);
	}

	template<template<class> class Order>
	[[nodiscard]] auto postorder(const_iterator_for<Order> where) const& noexcept {
		return this->view<traversal::PostOrder>(where);
	}

	template<template<class> class Order>
	void postorder(const_iterator_for<Order>) const&& = delete;

	[[nodiscard]] reference min() noexcept {
		return _data.head->left->value;
	}

	[[nodiscard]] const_reference min() const noexcept {
		return _data.head->left->value;
	}

	[[nodiscard]] reference max() noexcept {
		return _data.head->right->value;
	}

	[[nodiscard]] const_reference max() const noexcept {
		return _data.head->right->value;
	}

	[[nodiscard]] bool is_empty() const noexcept {
		return _data.size == 0;
	}

	[[nodiscard]] size_type size() const noexcept {
		return _data.size;
	}

	[[nodiscard]] size_type max_size() const noexcept {
		return std::min(
			static_cast<size_type>(std::numeric_limits<difference_type>::max()),
			static_cast<size_type>(-1) / sizeof(_NodeType)
		);
	}

	[[nodiscard]] key_compare key_comp() const {
		return _comp;
	}

	[[nodiscard]] value_compare value_comp() const {
		return value_compare(this->key_comp());
	}

	template<class... Args>
	std::pair<iterator, bool> emplace(Args&&... args) {
		// Insert by perfectly forwarding args
		const auto result = this->_emplace(std::forward<Args>(args)...);
		return { iterator(result.first), result.second };
	}

	template<class... Args>
	iterator emplace_hint(const_iterator hint, Args&&... args) {
		// Insert with hint by perfectly forwarding args
		return iterator(this->_emplace_hint(hint.ptr, std::forward<Args>(args)...));
	}

	std::pair<iterator, bool> insert(const value_type& val)
		requires (!_isMulti)
	{
		// Insert by copying val
		const auto result = this->_emplace(val);
		return { iterator(result.first), result.second };
	}

	iterator insert(const value_type& val)
		requires (_isMulti)
	{
		// Insert by copying val
		return iterator(this->emplace(val).first);
	}

	std::pair<iterator, bool> insert(value_type&& val)
		requires (!_isMulti)
	{
		// Insert by moving val
		const auto result = this->_emplace(std::move(val));
		return { iterator(result.first), result.second };
	}

	iterator insert(value_type&& val)
		requires (_isMulti)
	{
		// Insert by moving val
		return iterator(this->emplace(std::move(val)).first);
	}

	iterator insert(const_iterator hint, const value_type& val) {
		// Insert with hint by copying val
		return iterator(this->_emplace_hint(hint.ptr, val));
	}

	iterator insert(const_iterator hint, value_type&& val) {
		// Insert with hint by moving val
		return iterator(this->_emplace_hint(hint.ptr, std::move(val)));
	}

	template<std::input_iterator It, std::sentinel_for<It> Se>
	void insert(It first, const Se last) {
		// Insert range [first, last)
		for (; first != last; ++first) {
			this->_emplace_hint(_data.head, *first);
		}
	}

	void insert(std::initializer_list<value_type> initList) {
		// Insert initList
		this->insert(initList.begin(), initList.end());
	}

	auto insert(node_handle&& handle) {
		// Insert node from handle
		if (handle.is_empty()) {
			if constexpr (_isMulti) {
				return this->end();
			}
			else {
				return insert_return_type{ this->end(), false, node_handle{} };
			}
		}

		const auto node = handle.get_pointer();
		const auto& key = Traits::key_from_node(node->value);

		_NodeFindResult<_NodePointer> result;
		if constexpr (_isMulti) {
			result = this->_find_upper_bound(key);
		}
		else {
			result = this->_find_lower_bound(key);
			if (this->_is_lower_bound_duplicate(result.bound, key)) {
				return insert_return_type{ iterator(result.bound), false, std::move(handle) };
			}
		}

		this->_check_max_size();

		node->left	= _data.head;
		node->right = _data.head;

		const auto inserted = _data.insert(result.location, handle._release());
		if constexpr (_isMulti) {
			return iterator(inserted);
		}
		else {
			return insert_return_type{ iterator(inserted), true, std::move(handle) };
		}
	}

	iterator insert(const_iterator hint, node_handle&& handle) {
		// Insert node from handle with hint
		if (handle.is_empty()) {
			return this->end();
		}

		const auto node = handle.get_pointer();
		const auto& key = Traits::key_from_node(node->value);
		const auto result = this->_find_hint(hint.ptr, key);
		if (result.isDuplicate) {
			return iterator(result.location.parent);
		}

		this->_check_max_size();

		node->left	= _data.head;
		node->right = _data.head;
		return iterator(_data.insert(result.location, handle._release()));
	}

	iterator erase(iterator where) noexcept
		requires (_isMap)
	{
		// Erase element at where
		return iterator(this->_erase(where));
	}

	iterator erase(const_iterator where) noexcept {
		// Erase element at where
		return iterator(this->_erase(where));
	}

	iterator erase(const_iterator first, const_iterator last) noexcept {
		// Erase range [first, last)
		return iterator(this->_erase(first, last));
	}

	size_type erase(const key_type& key)
		noexcept(noexcept(this->_equal_range(key)))
	{
		// Erase all elements matching key
		return this->_erase(this->_equal_range(key));
	}

	/*
		STL requires C++23 for heterogeneous look up.
		Use with caution.
	*/
	template<class KeyT, class Comp = key_compare>
		requires requires {
			typename Comp::is_transparent;
			requires !concepts::implicitly_convertible_to<KeyT, const_iterator>;
			requires !concepts::implicitly_convertible_to<KeyT, iterator>;
		}
	size_type erase(KeyT&& key)
		noexcept(noexcept(this->_equal_range(key)))
	{
		// Erase all elements equivalent to key
		return this->_erase(this->_equal_range(key));
	}

	void clear() noexcept {
		// Erase all elements
		_data.clear_subtree(_data.head->parent);
		_data.head->left	= _data.head;
		_data.head->right	= _data.head;
		_data.head->parent	= _data.head;
		_data.size = 0;
	}

	void swap(_BSTree& other) noexcept {
		// Swap with other
		using std::swap;
		if (this != std::addressof(other)) {
			_data.swap(other._data);
			swap(_comp, other._comp);
		}
	}

	[[nodiscard]] iterator find(const key_type& key) {
		// Find the first element matching key
		return iterator(this->_find(key));
	}

	[[nodiscard]] const_iterator find(const key_type& key) const {
		// Find the first element matching key
		return const_iterator(this->_find(key));
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] iterator find(const KeyT& key) {
		// Find the first element equivalent to key
		return iterator(this->_find(key));
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] const_iterator find(const KeyT& key) const {
		// Find the first element equivalent to key
		return const_iterator(this->_find(key));
	}

	[[nodiscard]] bool contains(const key_type& key) const {
		// Check if tree contains element matching key
		return this->_is_lower_bound_duplicate(this->_find_lower_bound(key).bound, key);
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] bool contains(const KeyT& key) const {
		// Check if tree contains element equivalent to key
		return this->_is_lower_bound_duplicate(this->_find_lower_bound(key).bound, key);
	}

	[[nodiscard]] size_type count(const key_type& key) const {
		// Count all elements matching key
		if constexpr (_isMulti) {
			const auto result = this->_equal_range(key);
			return static_cast<size_type>(std::distance(const_iterator(result.first), const_iterator(result.second)));
		}
		else {
			return this->_is_lower_bound_duplicate(this->_find_lower_bound(key).bound, key);
		}
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] size_type count(const KeyT& key) const {
		// Count all elements equivalent to key
		const auto result = this->_equal_range(key);
		return static_cast<size_type>(std::distance(const_iterator(result.first), const_iterator(result.second)));
	}

	[[nodiscard]] iterator lower_bound(const key_type& key) {
		// Find the first element not less than key
		return iterator(this->_find_lower_bound(key).bound);
	}

	[[nodiscard]] const_iterator lower_bound(const key_type& key) const {
		// Find the first element not less than key
		return const_iterator(this->_find_lower_bound(key).bound);
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] iterator lower_bound(const KeyT& key) {
		// Find the first element not less than key by equivalent comparison
		return iterator(this->_find_lower_bound(key).bound);
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] const_iterator lower_bound(const KeyT& key) const {
		// Find the first element not less than key equivalent comparison
		return const_iterator(this->_find_lower_bound(key).bound);
	}

	[[nodiscard]] iterator upper_bound(const key_type& key) {
		// Find the first element greater than key
		return iterator(this->_find_upper_bound(key).bound);
	}

	[[nodiscard]] const_iterator upper_bound(const key_type& key) const {
		// Find the first element greater than key
		return const_iterator(this->_find_upper_bound(key).bound);
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] iterator upper_bound(const KeyT& key) {
		// Find the first element greater than key equivalent comparison
		return iterator(this->_find_upper_bound(key).bound);
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] const_iterator upper_bound(const KeyT& key) const {
		// Find the first element greater than key equivalent comparison
		return const_iterator(this->_find_upper_bound(key).bound);
	}

	[[nodiscard]] std::pair<iterator, iterator> equal_range(const key_type& key) {
		// Find the range of elements matching key
		const auto result = this->_equal_range(key);
		return { iterator(result.first), iterator(result.second) };
	}

	[[nodiscard]] std::pair<const_iterator, const_iterator> equal_range(const key_type& key) const {
		// Find the range of elements matching key
		const auto result = this->_equal_range(key);
		return { const_iterator(result.first), const_iterator(result.second) };
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] std::pair<iterator, iterator> equal_range(const KeyT& key) {
		// Find the range of elements equivalent to key
		const auto result = this->_equal_range(key);
		return { iterator(result.first), iterator(result.second) };
	}

	template<class KeyT>
		requires requires { typename key_compare::is_transparent; }
	[[nodiscard]] std::pair<const_iterator, const_iterator> equal_range(const KeyT& key) const {
		// Find the range of elements equivalent to key
		const auto result = this->_equal_range(key);
		return { const_iterator(result.first), const_iterator(result.second) };
	}

	node_handle extract(const_iterator where) {
		// Extract node at where, return its node_handle
		return node_handle::make(_data.extract(where));
	}

	node_handle extract(const key_type& key) {
		// Extract node with key, return its node_handle
		const auto where = this->find(key);
		if (where == this->end()) {
			return node_handle{};
		}
		return this->extract(where);
	}

	template<class, template<class...> class>
	friend class _BSTree;

	template<class OtherTraits, template<class...> class OtherVal>
	void merge(_BSTree<OtherTraits, OtherVal>& other) {
		// Merge with other
		if constexpr (std::is_same_v<_BSTree, _BSTree<OtherTraits, OtherVal>>) {
			if (this == std::addressof(other)) {
				return;
			}
		}

		auto first = other.begin();
		while (!first.ptr->isNil) {
			const _NodePointer currNode = first.ptr;
			++first; // Important: increment iterator before extraction

			const auto& key = Traits::key_from_node(currNode->value);

			_NodeFindResult<_NodePointer> result;
			if constexpr (_isMulti) {
				result = this->_find_upper_bound(key);
			}
			else {
				result = this->_find_lower_bound(key);
				if (this->_is_lower_bound_duplicate(result.bound, key)) {
					continue;
				}
			}

			this->_check_max_size();
			// Extract from other and reset links
			const auto extracted	= other._data.extract(const_iterator(currNode));
			extracted->left			= _data.head;
			extracted->right		= _data.head;
			// Insert back into *this
			_data.insert(result.location, extracted); // Handle extracted->parent
		}
	}

	template<class OtherTraits, template<class...> class OtherVal>
	void merge(_BSTree<OtherTraits, OtherVal>&& other) {
		// Merge with other
		this->merge(other);
	}

#ifdef DEBUG_MODE
	void _node_print(_NodePointer node) {
		if constexpr (_isMap) {
			std::cout << "<" << node->value.first << ", " << std::fixed << std::setprecision(1) << node->value.second << ">";
		}
		else {
			std::cout << node->value;
		}
	}

	void level_order(const char* sep, bool printRoot = false) {
		// Print subtree at node in level-order
		_NodePointer root = _data.head->parent;
		if (root->isNil) {
			return;
		}

		_NodePointer bound = root;

		std::queue<_NodePointer> nodesQueue;
		nodesQueue.push(root);
		while (!nodesQueue.empty()) {
			const _NodePointer node = nodesQueue.front();

			if (printRoot) {
				std::cout << "[";
				if (node->parent->isNil) {
					std::cout << "-]";
				}
				else {
					const auto key = Traits::key_from_node(node->parent->value);
					std::cout << std::fixed << std::setprecision(1) << key << "]";
				}
			}

			std::cout << "-";
			this->_node_print(node);
			std::cout << " ";

			const bool isBound = node == bound;
			if (isBound) {
				std::cout << sep;
			}

			nodesQueue.pop();
			if (!node->left->isNil) {
				nodesQueue.push(node->left);
				if (isBound) {
					bound = node->left;
				}
			}
			if (!node->right->isNil) {
				nodesQueue.push(node->right);
				if (isBound) {
					bound = node->right;
				}
			}
		}
		std::cout << "\n";
	}
#endif // DEBUG_MODE

private:
	template<std::input_iterator It, std::sentinel_for<It> Se>
	void _construct_range(It first, Se last) {
		// Construct from range [first, last)
		_TreeConstructGuard<_MyVal> guard(std::addressof(_data));
		this->insert(std::move(first), std::move(last));
		guard.release();
	}

	template<_CopyStrategy _strat>
	_NodePointer _copy_node(_NodePointer node) {
		// Construct new node by copying or moving node->value
		const auto& val = node->value;
		if constexpr (_strat == _CopyStrategy::Copy) {
			return _data.copy_node(node, val);
		}
		else {
			if constexpr (_isMap) {
				return _data.copy_node(
					node,
					std::pair<const key_type&, typename value_type::second_type&&>(
						const_cast<key_type&>(val.first), std::move(val.second)
					)
				);
			}
			else {
				return _data.copy_node(node, std::move(val));
			}
		}
	}

	template<_CopyStrategy _strat>
	_NodePointer _copy_subtree(_NodePointer oldRoot, _NodePointer where) {
		// Copy subtree at oldRoot into where recursively
		_NodePointer newRoot = _data.head;
		if (!oldRoot->isNil) {
			newRoot = this->_copy_node<_strat>(oldRoot);
			newRoot->parent = where;

			_SubtreeCopyGuard<_MyVal> guard(std::addressof(_data), newRoot);
			newRoot->left	= this->_copy_subtree<_strat>(oldRoot->left, newRoot);
			newRoot->right	= this->_copy_subtree<_strat>(oldRoot->right, newRoot);
			guard.release();
		}
		return newRoot;
	}

	template<_CopyStrategy _strat>
	void _copy(const _BSTree& other) {
		// Copy entire tree from other
		_data.head->parent = this->_copy_subtree<_strat>(other._data.head->parent, _data.head);
		_data.size = other._data.size;
		// Update leftmost and rightmost nodes
		if (_data.head->parent->isNil) { // Empty tree
			_data.head->left	= _data.head;
			_data.head->right	= _data.head;
		}
		else { // Non-empty tree, find min and max
			_data.head->left	= _MyVal::min(_data.head->parent);
			_data.head->right	= _MyVal::max(_data.head->parent);
		}
	}

	template<class KeyT>
	[[nodiscard]] bool _is_lower_bound_duplicate(_NodePointer bound, const KeyT& key) const {
		// Check if key is duplicate
		return !bound->isNil && !static_cast<bool>(_comp(key, Traits::key_from_node(bound->value)));
	}

	template<class KeyT>
	[[nodiscard]] _NodeFindResult<_NodePointer> _find_lower_bound(const KeyT& key) const {
		/*
			Find the smallest (or leftmost in-order) node that is not less than key (or does not satisfy _comp(node value, key))

			Traverse the whole path downwards from root until nullptr is reached.
			At each node, perform exactly 01 comparison using _comp::operator() on key and node value.

			Let N be the total number of nodes:
			Best case:		O(1),		using 01 comparison (root case)
			Worst case:		O(log2(N)), using log2(N) comparisons
			Average case:	O(log2(N))
		*/
		_NodeFindResult<_NodePointer> result{ { _data.head->parent, _NodeChild::RIGHT }, _data.head };

		_NodePointer currNode = result.location.parent;
		while (!currNode->isNil) {
			result.location.parent = currNode;
			if (static_cast<bool>(_comp(Traits::key_from_node(currNode->value), key))) {
				result.location.child	= _NodeChild::RIGHT;
				currNode				= currNode->right;
			}
			else {
				result.location.child	= _NodeChild::LEFT;
				result.bound			= currNode;
				currNode				= currNode->left;
			}
		}
		return result;
	}

	template<class KeyT>
	[[nodiscard]] _NodeFindResult<_NodePointer> _find_upper_bound(const KeyT& key) const {
		// Find the smallest (or leftmost in-order) node that is strictly greater than key (or satisfies _comp(key, node value))
		_NodeFindResult<_NodePointer> result{ { _data.head->parent, _NodeChild::RIGHT }, _data.head };

		_NodePointer currNode = result.location.parent;
		while (!currNode->isNil) {
			result.location.parent = currNode;
			if (static_cast<bool>(_comp(key, Traits::key_from_node(currNode->value)))) {
				result.location.child	= _NodeChild::LEFT;
				result.bound			= currNode;
				currNode				= currNode->left;
			}
			else {
				result.location.child	= _NodeChild::RIGHT;
				currNode				= currNode->right;
			}
		}
		return result;
	}

	template<class KeyT>
	[[nodiscard]] _NodeFindHintResult<_NodePointer> _find_hint(_NodePointer hintNode, const KeyT& key) const {
		// Find node insert location using hintNode
		const _NodePointer head = _data.head;
		if constexpr (_isMulti) {
			if (hintNode->isNil) {
				// Insert at end if >= last element
				if (head->parent->isNil || static_cast<bool>(_comp(key, Traits::key_from_node(head->right->value)))) {
					return { { head->right, _NodeChild::RIGHT }, false };
				}
				// hintNode is this->end(), it must be closer to the end of equivalent nodes
				return { this->_find_upper_bound(key).location, false };
			}

			if (hintNode == head->left) {
				// Insert at begin if <= first element
				if (!static_cast<bool>(_comp(Traits::key_from_node(hintNode->value), key))) {
					return { { hintNode, _NodeChild::LEFT }, false };
				}
				// hintNode is this->begin(), it must be closer to the beginning of equivalent nodes
				return { this->_find_lower_bound(key).location, false };
			}

			if (!static_cast<bool>(_comp(Traits::key_from_node(hintNode->value), key))) {
				// key <= *hintNode
				const _NodePointer prevNode = (--const_iterator(hintNode)).ptr;
				if (static_cast<bool>(_comp(key, Traits::key_from_node(prevNode->value)))) {
					// key <= *hintNode and key >= *prevNode, insert here
					if (prevNode->right->isNil) {
						return { { prevNode, _NodeChild::RIGHT } , false };
					}
					else {
						return { { hintNode, _NodeChild::LEFT }, false };
					}
				}
				// key goes before *hintNode, hintNode must be closer to the end of equivalent nodes
				return { this->_find_upper_bound(key).location, false };
			}
			// key goes after *hintNode, hintNode must be closer to the beginning of equivalent nodes
			return { this->_find_lower_bound(key).location, false };
		}
		else {
			if (hintNode->isNil) { // Insert at end if > last element
				if (head->parent->isNil || static_cast<bool>(_comp(Traits::key_from_node(head->right->value), key))) {
					return { { head->right, _NodeChild::RIGHT }, false };
				}
			}
			else if (hintNode == head->left) { // Insert at begin if < first element
				if (static_cast<bool>(_comp(key, Traits::key_from_node(hintNode->value)))) {
					return { { hintNode, _NodeChild::LEFT }, false };
				}
			}
			else if (static_cast<bool>(_comp(key, Traits::key_from_node(hintNode->value)))) {
				// key < *hintNode
				const _NodePointer prevNode = (--const_iterator(hintNode)).ptr;
				if (static_cast<bool>(_comp(Traits::key_from_node(prevNode->value), key))) {
					// key < *hintNode and key > *prevNode, insert here
					if (prevNode->right->isNil) {
						return { { prevNode, _NodeChild::RIGHT }, false };
					}
					else {
						return { { hintNode, _NodeChild::LEFT }, false };
					}
				}
			}
			else if (static_cast<bool>(_comp(Traits::key_from_node(hintNode->value), key))) {
				// key > *hintNode
				const _NodePointer nextNode = (++const_iterator(hintNode)).ptr;
				if (nextNode->isNil || static_cast<bool>(_comp(key, Traits::key_from_node(nextNode->value)))) {
					// key > *hintNode and key < *nextNode, insert here
					if (hintNode->right->isNil) {
						return { { hintNode, _NodeChild::RIGHT }, false };
					}
					else {
						return { { nextNode, _NodeChild::LEFT }, false };
					}
				}
			}
			else { // Duplicate value, don't insert
				return { { hintNode, _NodeChild::LEFT, }, true };
			}
			// Incorrect hint, key is not in the proximity of *hintNode. Resort to the usual find method
			const auto result = this->_find_lower_bound(key);
			if (this->_is_lower_bound_duplicate(result.bound, key)) {
				return { { result.bound, _NodeChild::UNUSED }, true };
			}
			return { result.location, false };
		}
	}

	template<class KeyT>
	std::pair<_NodePointer, _NodePointer> _equal_range(const KeyT& key) const
		noexcept(
			compare::is_nothrow_compare<key_compare, key_type, KeyT> &&
			compare::is_nothrow_compare<key_compare, KeyT, key_type>
		)
	{
		// Find the range of nodes equivalent to key
		_NodePointer currNode	= _data.head->parent;
		_NodePointer lowNode	= _data.head; // end() if search fails
		_NodePointer highNode	= _data.head; // end() if search fails
		while (!currNode->isNil) {
			if (static_cast<bool>(_comp(Traits::key_from_node(currNode->value), key))) {
				currNode = currNode->right; // Descend right subtree
			}
			else { // currNode is not less than key, remember it
				if (highNode->isNil && static_cast<bool>(_comp(key, Traits::key_from_node(currNode->value)))) {
					highNode = currNode; // currNode is greater than key, remember it
				}

				lowNode		= currNode;
				currNode	= currNode->left; // Descend left subtree
			}
		}

		currNode = highNode->isNil ? _data.head->parent : highNode->left; // Continue searching for upper bound
		while (!currNode->isNil) {
			if (static_cast<bool>(_comp(key, Traits::key_from_node(currNode->value)))) { // currNode is greater than key, remember it
				highNode = currNode;
				currNode = currNode->left; // Descend left subtree
			}
			else {
				currNode = currNode->right; // Descend right subtree
			}
		}
		return { lowNode, highNode };
	}

	template<class... Args>
	std::pair<_NodePointer, bool> _emplace(Args&&... args) {
		// Insert by perfectly forwarding args
		using key_extractor = typename Traits::template in_place_key_extractor<Args...>;

		_NodePointer newNode;
		_NodeFindResult<_NodePointer> result;
		if constexpr (!_isMulti && key_extractor::isExtractable) {
			// Extract key from args and use it for searching without constructing a potentially unused node
			const auto& key = key_extractor::extract(args...);

			result = this->_find_lower_bound(key);
			if (this->_is_lower_bound_duplicate(result.bound, key)) { // Constructing a temporary node would be wasted here
				return { result.bound, false };
			}

			this->_check_max_size();

			newNode = _BSTreeTempNodeGuard<_NodeType>(_data.head, std::forward<Args>(args)...).release();
		}
		else {
			_BSTreeTempNodeGuard<_NodeType> guard(std::addressof(_data).head, std::forward<Args>(args)...); // Create temporary node for initial search

			const auto& key = Traits::key_from_node(guard.node->value);
			if constexpr (_isMulti) {
				result = this->_find_upper_bound(key);
			}
			else {
				result = this->_find_lower_bound(key); // Find insert location
				if (this->_is_lower_bound_duplicate(result.bound, key)) { // Duplicate check
					return { result.bound, false };
				}
			}

			this->_check_max_size();

			newNode = guard.release(); // Safe to insert, release temp node, transfer ownership to *this

		}
		return { _data.insert(result.location, newNode), true };
	}

	template<class... Args>
	_NodePointer _emplace_hint(_NodePointer hintNode, Args&&... args) {
		// Insert by perfectly forwarding args with hint
		using key_extractor = typename Traits::template in_place_key_extractor<Args...>;

		_NodePointer newNode;
		_NodeFindHintResult<_NodePointer> result;
		if constexpr (!_isMulti && key_extractor::isExtractable) {
			result = this->_find_hint(hintNode, key_extractor::extract(args...));
			if (result.isDuplicate) {
				return result.location.parent;
			}

			this->_check_max_size();

			newNode = _BSTreeTempNodeGuard<_NodeType>(_data.head, std::forward<Args>(args)...).release();
		}
		else {
			_BSTreeTempNodeGuard<_NodeType> guard(std::addressof(_data).head, std::forward<Args>(args)...); // Create temporary node for initial search

			result = this->_find_hint(hintNode, Traits::key_from_node(guard.node->value));
			if constexpr (!_isMulti) {
				if (result.isDuplicate) {
					return result.location.parent;
				}
			}

			this->_check_max_size();

			newNode = guard.release();

		}
		return _data.insert(result.location, newNode);
	}

	_NodePointer _erase(const_iterator where) noexcept {
		// Erase element at where, return the next in-order node
		const auto next = (++const_iterator(where));
		_NodeType::free_node(_data.extract(where));
		return next.ptr;
	}

	_NodePointer _erase(const_iterator first, const_iterator last) noexcept {
		// Erase range [first, last)
		if (first == this->begin() && last == this->end()) { // Erase all elements
			this->clear();
			return last.ptr;
		}
		// Erase nodes one at a time
		while (first != last) {
			this->_erase(first++);
		}
		return last.ptr;
	}

	size_type _erase(const std::pair<_NodePointer, _NodePointer> where) noexcept {
		// Erase range [where.first, where.second)
		const auto first	= const_iterator(where.first);
		const auto last		= const_iterator(where.second);
		const auto count	= static_cast<size_type>(std::distance(first, last));
		this->_erase(first, last);
		return count;
	}

	template<class KeyT>
	[[nodiscard]] _NodePointer _find(const KeyT& key) const {
		// Find the first element equivalent to key
		const auto result = this->_find_lower_bound(key);
		if (this->_is_lower_bound_duplicate(result.bound, key)) {
			return result.bound;
		}
		return _data.head;
	}

	template<class Order>
	[[nodiscard]] _NodePointer _get_first_node() const noexcept {
		// Find the first node in traversal range for Order
		if constexpr (std::same_as<Order, traversal::InOrder<_MyVal>>) {
			return _data.head->left; // Optimized: Shortcut from sentinel to min node
		}
		else if constexpr (std::same_as<Order, traversal::PreOrder<_MyVal>>) {
			return _data.head->parent;
		}
		else if constexpr (std::same_as<Order, traversal::PostOrder<_MyVal>>) {
			/*
			Optimized:
			The path to the first post-order node follows left children until it reaches the leftmost node.
			Use the cached leftmost node to skip that path from the root.
			
			If it is a leaf, it is the first node.
			Otherwise, continue the post-order-first search in its right subtree, preferring a left child,
			then a right child, until reaching a leaf.
			The result need not be that subtree's min.
			*/
			return _MyVal::postorder_first(_data.head->left);
		}
		else {
			static_assert(false, "Unknown traversal order");
		}
	}

	template<class Iter, class ConstIter>
	[[nodiscard]] TreeView<Iter, ConstIter> _make_view(_NodePointer root) const {
		// Create a view of the entire tree or subtree at root
		using Order = typename Iter::traversal_order;

		if (root->isNil) { // Empty view
			return { Iter(root), Iter(_data.head), Iter(_data.head) };
		}

		if (root->parent->isNil) { // View of the entire tree
			return { Iter(root), Iter(this->_get_first_node<Order>()), Iter(_data.head) };
		}
		// View of subtree at root
		const _NodePointer first	= Order::first(root);
		const _NodePointer last		= Order::last(root);
		return { Iter(root), Iter(first), Iter(Order::next(last)) };
	}

	void _check_max_size() const {
		if (_data.size >= this->max_size()) {
			this->_length_error();
		}
	}

	[[noreturn]] static void _length_error() {
		throw std::length_error("Max size exceeded!");
	}

private:
	_MyVal		_data;
	key_compare	_comp; // Key comparator for keeping order
};
#endif // TREE_CORE_H
