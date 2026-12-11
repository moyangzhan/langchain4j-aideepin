package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.override.MybatisMapperProxy;
import org.apache.ibatis.session.SqlSession;

import java.lang.reflect.Method;
import java.lang.reflect.Proxy;
import java.util.concurrent.ConcurrentHashMap;

import static org.mockito.Mockito.mock;

/**
 * 测试替身：MyBatis-Plus 的 mapper 代理，接口上的每次调用都转交给 Mockito mock。
 * <p>
 * Test stand-in: a proxy of a MyBatis-Plus mapper that forwards every call to a Mockito mock.
 * </p>
 */
final class MapperFixtures {

    private MapperFixtures() {
    }

    static <T> T proxy(Class<T> type, T delegate) {
        MybatisMapperProxy<T> handler = new MybatisMapperProxy<>(mock(SqlSession.class), type, new ConcurrentHashMap<>()) {
            @Override
            public Object invoke(Object proxy, Method method, Object[] args) throws Throwable {
                return method.invoke(delegate, args);
            }
        };
        return type.cast(Proxy.newProxyInstance(type.getClassLoader(), new Class<?>[]{type}, handler));
    }
}
