package top.kzre.krro.ui.core.spec;

/**
 * 元素对象抽象。用在对外提供硬查询的api
 */
public interface IElement {

    /**
     * 用户设置的Id
     */
    Object getId();

    /**
     * 判断元素身份的有效key，用户手动指定，或者模式按vnode路径生成.
     */
    Object getKey();

    /**
     * 元素宽度，未乘DPI
     */
    double getWidth();

    /**
     * 元素高度，未乘DPI
     */
    double getHeight();

    /**
     * 获取x轴坐标，相对于视口的绝对坐标
     */
    double getX();
    /**
     * 获取y轴坐标，相对于视口的绝对坐标
     */
    double getY();

    /**
     * 获取原生元素对象
     * @return
     */
    Object nativeObject();
}
